# super_ops.R
# ::rtemis::
# 2024- EDG rtemis.org

# %% supervised_type ----
#' Supervised learning task of a data set
#'
#' The class of the outcome, the last column, determines the task.
#'
#' @param dat Tabular data: Outcome in the last column.
#'
#' @return Character \{"Regression", "Classification", "Survival"\}.
#'
#' @author EDG
#' @keywords internal
#' @noRd
supervised_type <- function(dat) {
  y <- outcome(dat)
  if (is.factor(y)) {
    "Classification"
  } else if (is_survival_outcome(y)) {
    "Survival"
  } else {
    "Regression"
  }
} # /rtemis::supervised_type

#' Re-attach an outcome column to transformed features
#'
#' Features and outcome are separated for preprocessing and decomposition, then
#' put back in rtemis's layout: outcome last. Row count is unchanged by either
#' transformation, which is what makes re-attaching by position safe.
#'
#' @param features_df data.frame: Transformed features.
#' @param outcome_value Vector: The outcome, in the original row order.
#' @param outcome_nm Character: Name to give the outcome column.
#'
#' @return data.frame with the outcome as its last column.
#'
#' @author EDG
#' @keywords internal
#' @noRd
attach_outcome <- function(features_df, outcome_value, outcome_nm) {
  out <- as.data.frame(features_df)
  if (NROW(out) != length(outcome_value)) {
    rtemis.core::abort(
      "Transformation changed the case count, so the outcome can no longer be aligned to it.",
      class = c("rtemis_dim_error", "rtemis_data_error")
    )
  }
  out[[outcome_nm]] <- outcome_value
  out
} # /rtemis::attach_outcome


#' Per-case class probabilities in their stored shape
#'
#' One row per case and one column per class -- except in the binary case, where
#' every backend reduces to a single score per case (the positive class's
#' probability) and the matrix therefore has one column.
#'
#' Applied wherever probabilities leave a backend, so that
#' `Classification@predicted_prob_*` and `predict()` are the same shape whatever
#' produced them and whatever the class count. A property that is a vector for
#' one task and a matrix for another cannot be declared in a schema, and makes
#' every consumer branch on the class count to read it.
#'
#' Named columns are reordered to outcome level order; unnamed columns are
#' labeled in that order. Binary results retain the positive class column, so a consumer
#' reading the matrix -- the long predictions table rtemislive plots, above
#' all -- does not have to know rtemis's column order to interpret it.
#'
#' @param x Numeric vector, matrix or data frame: Backend probabilities.
#' @param levels Optional Character: Outcome levels, in factor order.
#' @param binclasspos Integer \{1, 2\}: Which level is the positive class, used
#'   to name the single column of a binary matrix.
#'
#' @return Numeric matrix, or NULL if `x` is NULL.
#'
#' @author EDG
#' @keywords internal
#' @noRd
prob_matrix <- function(x, levels = NULL, binclasspos = 2L) {
  if (is.null(x)) {
    return(NULL)
  }
  # glmnet's multinomial `predict()` returns cases x classes x lambdas, and
  # rtemis asks for one lambda. Drop the degenerate dimension explicitly:
  # `as.matrix()` on a 3-D array flattens it to a single column instead.
  if (!is.null(dim(x)) && length(dim(x)) > 2L) {
    if (any(dim(x)[-(1:2)] != 1L)) {
      rtemis.core::abort(
        "Predicted probabilities must hold one value per case per class.",
        class = c("rtemis_dim_error", "rtemis_data_error")
      )
    }
    x <- array(x, dim(x)[1:2], dimnames = dimnames(x)[1:2])
  }
  out <- if (is.null(dim(x))) matrix(x, ncol = 1L) else as.matrix(x)
  if (!is.null(levels)) {
    expected <- if (length(levels) == 2L && ncol(out) == 1L) {
      levels[[binclasspos]]
    } else {
      levels
    }
    if (ncol(out) != length(expected)) {
      rtemis.core::abort(
        "Probability columns must match the outcome levels.",
        class = c("rtemis_dim_error", "rtemis_data_error")
      )
    }
    columns <- colnames(out)
    if (is.null(columns) || ncol(out) == 1L) {
      colnames(out) <- expected
    } else {
      if (anyDuplicated(columns) || !setequal(columns, expected)) {
        rtemis.core::abort(
          "Probability column names must identify every outcome level once.",
          class = c("rtemis_dim_error", "rtemis_data_error")
        )
      }
      if (!identical(columns, expected)) {
        out <- out[, match(expected, columns), drop = FALSE]
      }
    }
    if (length(levels) == 2L && ncol(out) == 2L) {
      out <- out[, binclasspos, drop = FALSE]
    }
  }
  out
} # /rtemis::prob_matrix


#' The positive class's probability, one score per case
#'
#' The inverse of `prob_matrix()` for the consumers that take a single score per
#' case: AUC, the Brier score, calibration. Returns NULL for a multiclass
#' matrix, which has no single score, so a caller guarding on NULL needs no
#' separate check of the class count. A bare vector passes through, since
#' `classification_metrics()` is called directly with one.
#'
#' @param x Numeric vector or matrix: Class probabilities.
#'
#' @return Numeric vector, or NULL.
#'
#' @author EDG
#' @keywords internal
#' @noRd
positive_prob <- function(x) {
  if (is.null(x) || NCOL(x) != 1L) {
    return(NULL)
  }
  as.numeric(x)
} # /rtemis::positive_prob


# %% probability_bound ----
#' Least distance of a probability from 0 and 1
#'
#' `n` cases cannot resolve a probability finer than one case in `n`, so half a
#' case is the smallest defensible distance from 0 and 1. The bound shrinks as
#' the number of cases grows.
#'
#' @param n_cases Integer: Number of calibration cases.
#'
#' @return Numeric scalar.
#'
#' @author EDG
#' @keywords internal
#' @noRd
probability_bound <- function(n_cases) {
  1 / (2 * n_cases)
} # /rtemis::probability_bound


# %% bound_probabilities ----
#' Keep probabilities away from 0 and 1
#'
#' Every value beyond the bound moves to it, so the order of the values holds
#' and values beyond it on the same side become equal.
#'
#' @param p Numeric vector: Probabilities.
#' @param bound Numeric (0, 0.5): Least distance from 0 and 1.
#'
#' @return Numeric vector.
#'
#' @author EDG
#' @keywords internal
#' @noRd
bound_probabilities <- function(p, bound) {
  pmin(pmax(p, bound), 1 - bound)
} # /rtemis::bound_probabilities


#' Convert probabilities to categorical (factor)
#'
#' @param x Numeric vector: Probabilities
#' @param levels Character vector: Class labels
#' @param binclasspos Integer: Index of the positive class for binary classification
#'
#' @return Factor
#' @author EDG
#'
#' @keywords internal
#' @noRd
#'
#' @examples
#' # Binary classification where "A" is the positive class, so .1 => B, .5 & .9 => A
#' prob2categorical(c(.1, .5, .9), c("A", "B"), 1)
#' # Binary classification where "B" is the positive class, so .1 => A, .5 & .9 => B
#' prob2categorical(c(.1, .5, .9), c("A", "B"), 2)
#' # Multi-class classification
#' prob <- matrix(c(.1, .3, .6, .05, .6, .35, .4, .3, .3), nrow = 3, byrow = TRUE)
#' prob2categorical(prob, c("A", "B", "C"))
prob2categorical <- function(x, levels, binclasspos = 2L) {
  n_classes <- length(levels)
  if (n_classes == 2) {
    # Binary classification: one score per case, whether it arrives as a bare
    # vector or as the one-column matrix `prob_matrix()` stores.
    stopifnot(binclasspos %in% c(1, 2))
    if (binclasspos == 1L) {
      levels <- rev(levels)
    }
    fitted <- factor(
      ifelse(as.numeric(x) >= .5, 1, 0),
      levels = c(0, 1),
      labels = levels
    )
  } else {
    # Multi-class classification
    stopifnot(length(levels) == ncol(x))
    fitted <- factor(
      apply(x, 1, which.max),
      levels = seq_len(n_classes),
      labels = levels
    )
  }
  fitted
} # /rtemis::prob2categorical


#' @keywords internal
#' @noRd
check_supervised_inputs <- function(x, y = NULL) {
  if (is.null(y) && NCOL(x) < 2) {
    rtemis.core::abort(
      "y is missing.",
      class = c("rtemis_null_input", "rtemis_input_error")
    )
  }
}

#' Move outcome to last column
#'
#' For a survival outcome held in a time and an event column, use
#' [set_survival_outcome].
#'
#' @param dat tabular dataset.
#' @param outcome_column Character: Name of outcome column.
#'
#' @return object of same class as `data`
#'
#' @author EDG
#' @export
#' @examples
#' ir <- set_outcome(iris, "Sepal.Length")
#' head(ir)
set_outcome <- function(dat, outcome_column) {
  check_character_scalar(outcome_column)
  # `match()`, not `grep()`: a column name is a name, not a pattern. `grep()`
  # matches a regular expression as a substring, so "age" would also select
  # `age_group` and make it the outcome, and the `.` in `Sepal.Length` would be
  # a wildcard.
  id <- match(outcome_column, names(dat))
  if (is.na(id)) {
    rtemis.core::abort(
      'Column "',
      outcome_column,
      '" not found in data.',
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  # Reorder columns
  # => Make S7 generic
  if (is.data.table(dat)) {
    dat[, c(setdiff(seq_len(NCOL(dat)), id), id), with = FALSE]
  } else {
    dat[, c(setdiff(seq_len(NCOL(dat)), id), id)]
  }
} # /rtemis::set_outcome


#' Set positive class
#'
#' Checks and sets the positive class for binary classification in a tabular dataset.
#'
#' @param x Tabular data, i.e. data.frame, data.table, or tbl_df (tibble): Input dataset. The last column will be treated as the outcome variable.
#' @param positive_class Character scalar: The name of the positive class. Must be one of the levels of the outcome variable.
#'
#' @return Tabular data of the same class as `x`, with the positive class set as the second level of the outcome factor.
#' @author EDG
#' @export
#' @examples
#' dat <- data.frame(x = rnorm(100), y = factor(sample(c("Case", "Control"), 100, replace = TRUE)))
#' levels(dat[["y"]])
#' dat <- set_positive_class(dat, "Case")
#' levels(dat[["y"]])
set_positive_class <- function(x, positive_class) {
  # Check outcome is factor with 2 levels and positive_class is one of them
  if (!is.factor(outcome(x))) {
    rtemis.core::abort(
      "You defined `positive_class`, but the outcome is not a factor.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  if (nlevels(outcome(x)) != 2L) {
    rtemis.core::abort(
      "You defined `positive_class`, but the outcome does not have 2 levels.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  if (!positive_class %in% levels(outcome(x))) {
    rtemis.core::abort(
      "You defined `positive_class` as '",
      positive_class,
      "', but the outcome levels are: ",
      paste(levels(outcome(x)), collapse = ", "),
      ".",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  if (positive_class == levels(outcome(x))[2L]) {
    # Already in correct order
    return(x)
  }
  # Reorder factor levels to put positive_class second
  if (is.data.table(x)) {
    set(
      x,
      j = outcome_name(x),
      value = factor(
        outcome(x),
        levels = c(
          setdiff(levels(outcome(x)), positive_class),
          positive_class
        )
      )
    )
  } else {
    x[[outcome_name(x)]] <- factor(
      outcome(x),
      levels = c(setdiff(levels(outcome(x)), positive_class), positive_class)
    )
    x
  }
} # /rtemis::set_positive_class


#' Make formula
#'
#' Makes a formula from a data.frame assuming the last column is the outcome
#'
#' @param x data.frame
#'
#' @return character
#' @author EDG
#'
#' @keywords internal
#' @noRd
make_formula <- function(x, output = "character") {
  outcome <- names(x)[NCOL(x)]
  out <- paste(outcome, "~ .")
  if (output == "formula") {
    as.formula(out, env = parent.env(parent.frame()))
  } else {
    out
  }
} # /rtemis::make_formula


# glm2table.R
# ::rtemis::
# 2021 EDG rtemis.org

#' Collect summary table from list of massGLMs with same predictors, different outcome
#' ("mass-y")
#'
#' @param x list of [glm] models
#' @param xnames Character, vector: names of models
#' @param include_anova Integer vector {1, 2, 3}: Output ANOVA Type I, II, and/or III
#' p-vals. Type I uses base R `anova()` (sequential); Types II and III use `car::Anova()`.
#' NA to skip.
#'
#' @return `data.table` with glm summaries
#' @author EDG
#'
#' @keywords internal
#' @noRd

glm2table <- function(x, xnames = NULL, include_anova = NA) {
  if (is.null(xnames)) {
    xnames <- if (!is.null(names(x))) {
      names(x)
    } else {
      paste0("Variable_", seq_along(x))
    }
  }

  if (any(c(2L, 3L) %in% include_anova)) {
    check_dependencies("car")
  }

  out <- data.table(
    Variable = xnames,
    do.call(
      rbind,
      c(lapply(x, function(l) {
        out <- t(coef(summary(l))[-1, , drop = FALSE])
        varnames <- gsub(".*\\$", "", colnames(out))
        parnames <- c("Coefficient_", "SE_", "t_value_", "p_value_")
        out <- c(out)
        names(out) <- c(outer(parnames, varnames, paste0))
        out
      }))
    )
  )

  # Convert p-vals equal to 0 to machine double eps
  # eps <- .Machine[["double.eps"]]
  # pvals_idc <- getnames(out, starts_with = "p_value")
  # # appease R CMD check:, use with = FALSE, not ..i
  # for (i in pvals_idc) {
  #   lteps <- out[, i, with = FALSE] < eps
  #   if (length(lteps) > 0) {
  #     if (info) {
  #       rtemis.core::info("Values < machine double eps converted to double eps")
  #     }
  #     out[, i, with = FALSE][lteps] <- eps
  #   }
  # }

  term_labels <- x[[1]] |>
    terms() |>
    attr("term.labels")

  if (1 %in% include_anova) {
    pvals1 <- t(sapply(
      x,
      \(i) anova(i, test = "F")[seq_along(term_labels), 5]
    ))
    colnames(pvals1) <- paste(
      "p_value type I",
      term_labels
    )
    out <- cbind(out, pvals1)
  }

  if (2 %in% include_anova) {
    pvals2 <- t(sapply(
      x,
      \(i) car::Anova(i, type = 2)[seq_along(term_labels), 3]
    ))
    colnames(pvals2) <- paste(
      "p_value type II",
      term_labels
    )
    out <- cbind(out, pvals2)
  }

  if (3 %in% include_anova) {
    pvals3 <- t(sapply(
      x,
      \(i) car::Anova(i, type = 3)[seq_along(term_labels) + 1, 3]
    ))
    colnames(pvals3) <- paste(
      "p_value type III",
      term_labels
    )
    out <- cbind(out, pvals3)
  }

  out
} # /rtemis::glm2table


#' Collect summary table (p-values) from list of massGAMs with same predictors,
#' different outcome ("massy")
#'
#' @param mods list of [mgcv::gam] models.
#' @param modnames Character, vector: names of models.
#'
#' @return `data.table` with GAM p-value summaries.
#' @author EDG
#'
#' @keywords internal
#' @noRd
gam2table <- function(mods, modnames = NULL) {
  if (is.null(modnames)) {
    modnames <- if (!is.null(names(mods))) {
      names(mods)
    } else {
      paste0("Model_", seq_along(mods))
    }
  }

  out <- data.table(
    Variable = modnames,
    do.call(
      rbind,
      c(lapply(mods, get_gam_pvals))
    )
  )
  setnames(out, names(out)[-1], paste("p_value", names(out)[-1]))
  out
} # /rtemis::gam2table


#' Get GAM model's p-values for parametric and spline terms
#'
#' @keywords internal
#' @noRd
get_gam_pvals <- function(m, warn = TRUE) {
  eps <- .Machine[["double.eps"]]
  ms <- summary(m)
  pvals <- cbind(
    # s terms
    as.data.frame(t(ms[["s.table"]][, 4])),
    # p terms
    as.data.frame(t(ms[["p.table"]][, 4]))[-1]
  )
  lteps <- pvals < eps
  if (any(lteps)) {
    if (warn) {
      warning("Values < machine double eps converted to double eps")
    }
    pvals[lteps] <- eps
  }
  pvals
} # rtemis::get_gam_pvals


#' Class Imbalance
#'
#' Calculate class imbalance as given by:
#' \deqn{I = K\cdot\sum_{i=1}^K (n_i/N - 1/K)^2}{I = K * sum(n_i/N - 1/K)^2}
#' where \eqn{K} is the number of classes, and \eqn{n_i} is the number of
#' instances of class \eqn{i}
#'
#' @param x Vector, factor: Outcome.
#'
#' @return Numeric.
#'
#' @author EDG
#' @export
#' @examples
#' # iris is perfectly balanced
#' class_imbalance(iris[["Species"]])
#' # Simulate imbalanced outcome
#' x <- factor(sample(c("A", "B"), size = 500L, replace = TRUE, prob = c(0.9, 0.1)))
#' class_imbalance(x)
class_imbalance <- function(x) {
  if (!is.factor(x)) {
    rtemis.core::abort(
      "Input must be a factor.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  K <- nlevels(x)
  N <- length(x)
  freq <- as.data.frame(table(x))

  K * sum(sapply(seq(K), function(i) (freq[["Freq"]][i] / N - 1 / K)^2))
} # /rtemis::class_imbalance


# %% project_frame ----
#' Select predictors and place the outcome last
#'
#' Applies a `SuperConfig`'s `outcome` and `features` to one dataset. Either may
#' be `NULL`, in which case rtemis's convention applies unchanged: the outcome
#' is the last column and every other column is a predictor.
#'
#' `weights` is kept whatever `features` says. The weights column is not a
#' predictor, but it has to survive selection so that `resolve_weights_column()`
#' can still find it; dropping it here would produce a missing-column error one
#' call later.
#'
#' @param dat Tabular data.
#' @param outcome Optional Character or `SurvivalOutcomeConfig`: Name of the
#'   outcome column, or the time and event columns of a survival outcome.
#' @param features Optional Character: Names of the predictor columns.
#' @param weights Optional Character: Name of the weights column.
#'
#' @return Tabular data with the selected columns, outcome last.
#'
#' @author EDG
#' @keywords internal
#' @noRd
project_frame <- function(
  dat,
  outcome = NULL,
  features = NULL,
  weights = NULL
) {
  if (is.null(outcome) && is.null(features)) {
    return(dat)
  }
  present <- names(dat)
  survival <- S7_inherits(outcome, SurvivalOutcomeConfig)
  outcome_columns <- if (survival) c(outcome@time, outcome@event) else outcome
  missing_named <- setdiff(c(outcome_columns, features, weights), present)
  if (length(missing_named) > 0L) {
    rtemis.core::abort(
      "Column(s) not in the data: ",
      paste(missing_named, collapse = ", "),
      ".\n  The data has: ",
      paste(present, collapse = ", "),
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  # With no `outcome` named, the convention still holds and the last column is
  # it -- so it has to be kept even when `features` does not list it.
  outcome_columns <- outcome_columns %||% present[length(present)]
  keep <- if (is.null(features)) {
    present
  } else {
    unique(c(features, weights, outcome_columns))
  }
  dat <- if (is.data.table(dat)) {
    dat[, keep, with = FALSE]
  } else {
    dat[, keep, drop = FALSE]
  }
  if (survival) {
    set_survival_outcome(
      dat,
      time = outcome@time,
      event = outcome@event,
      time_unit = outcome@time_unit
    )
  } else {
    set_outcome(dat, outcome_columns)
  }
} # /rtemis::project_frame

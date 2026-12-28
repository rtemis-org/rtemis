# check_input_data.R
# ::rtemis::
# EDG rtemis.org

# %% check_numeric_or_factor() ----
#' Require every predictor to be numeric or a factor
#'
#' Each other column is named with its class, and the message names the
#' conversion. A `bit64::integer64` column is refused: it stores its integers in
#' the bits of a double, which a matrix or a backend reads as another number.
#'
#' @param x tabular data: Predictors.
#'
#' @return NULL, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_numeric_or_factor <- function(x) {
  unsupported <- which(
    !predictor_types(x) %in% c("numeric", "factor")
  )
  n <- length(unsupported)
  if (n > 0L) {
    classes <- vapply(
      x[unsupported],
      function(col) class(col)[[1L]],
      character(1L)
    )
    rtemis.core::abort(
      n,
      ngettext(n, " predictor is", " predictors are"),
      " neither numeric nor a factor: ",
      paste0("`", names(x)[unsupported], "` (", classes, ")", collapse = ", "),
      ".\nConvert ",
      ngettext(n, "it", "each"),
      " to a factor with factor(), a logical to 0 and 1 with as.integer(), ",
      "or an integer64 to a number with as.numeric(), before training.",
      class = c("rtemis_data_error", "rtemis_input_error")
    )
  }
  invisible(NULL)
} # /rtemis::check_numeric_or_factor


# %% predictor_types ----
#' Type of each predictor
#'
#' Integer and double columns are both numeric, since a column of whole numbers
#' is read as either. An ordered factor is a factor.
#'
#' @param x tabular data: Predictors.
#'
#' @return Named character vector, one element per column: `"numeric"`,
#'   `"factor"`, or the class of a column that is neither.
#'
#' @author EDG
#' @keywords internal
#' @noRd
predictor_types <- function(x) {
  vapply(
    x,
    function(col) {
      if (is.factor(col)) {
        "factor"
      } else if (is.numeric(col) && !inherits(col, "integer64")) {
        "numeric"
      } else {
        class(col)[[1L]]
      }
    },
    character(1L)
  )
} # /rtemis::predictor_types


# %% check_predictor_types ----
#' Require the predictors of a data set to have the types of the training data
#'
#' A backend converts a column of another type in its own way, or predicts from
#' it without a warning, so the difference is refused before any backend reads
#' the data. Columns that `x` lacks, or has beyond `types`, are left to the
#' checks of names.
#'
#' @param x tabular data: Predictors.
#' @param types Named character vector: Output of `predictor_types()` for the
#'   training data.
#' @param where Character: The data in the message, such as `"newdata"`.
#'
#' @return NULL, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_predictor_types <- function(x, types, where) {
  shared <- intersect(names(types), names(x))
  expected <- types[shared]
  received <- predictor_types(x)[shared]
  differs <- which(received != expected)
  n <- length(differs)
  if (n > 0L) {
    rtemis.core::abort(
      "Each predictor of ",
      where,
      " must have its type in the training data:\n",
      paste0(
        "  `",
        shared[differs],
        "` must be ",
        ifelse(expected[differs] == "factor", "a factor", "numeric"),
        ", not ",
        received[differs],
        ".",
        collapse = "\n"
      ),
      "\nConvert labels to a factor with ",
      "`factor(x, levels = <levels in the training data>)`, and text or a ",
      "factor that holds numbers with `as.numeric(as.character(x))`.",
      class = c("rtemis_type_error", "rtemis_data_error")
    )
  }
  invisible(NULL)
} # /rtemis::check_predictor_types


# %% check_predictor_names ----
#' Require the predictors of the training data, in the same order
#'
#' A backend that reads a matrix matches columns by position.
#'
#' @param x tabular data: Predictors.
#' @param xnames Character vector: Names of the training predictors, in order.
#' @param where Character: The data in the message, such as `"newdata"`.
#'
#' @return NULL, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_predictor_names <- function(x, xnames, where) {
  if (!identical(names(x), xnames)) {
    extra_cols <- setdiff(names(x), xnames)
    missing_cols <- setdiff(xnames, names(x))
    rtemis.core::abort(
      "Predictor names and order in ",
      where,
      " must exactly match training data.\n",
      "Expected ",
      length(xnames),
      " columns; got ",
      NCOL(x),
      ".\n",
      if (length(extra_cols) > 0L) {
        paste0("Unexpected columns: ", paste(extra_cols, collapse = ", "))
      } else {
        "Unexpected columns: none."
      },
      "\n",
      if (length(missing_cols) > 0L) {
        paste0("Missing columns: ", paste(missing_cols, collapse = ", "))
      } else {
        "Missing columns: none."
      },
      if (length(extra_cols) == 0L && length(missing_cols) == 0L) {
        paste0(
          "\nThe columns are in another order. Expected: ",
          paste(xnames, collapse = ", "),
          "."
        )
      },
      class = c("rtemis_dim_error", "rtemis_data_error")
    )
  }
  invisible(NULL)
} # /rtemis::check_predictor_names


# %% check_training_levels ----
#' Require factor predictors to hold levels of the training data
#'
#' For a model with one coefficient per level, which has none for another level.
#'
#' @param x tabular data: Predictors.
#' @param xlevels Optional named list: Levels of each training factor.
#' @param algorithm Character: Algorithm name.
#'
#' @return NULL, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_training_levels <- function(x, xlevels, algorithm) {
  for (nm in names(xlevels)) {
    new_levels <- setdiff(unique(as.character(x[[nm]])), c(xlevels[[nm]], NA))
    if (length(new_levels) > 0L) {
      rtemis.core::abort(
        "Predictor `",
        nm,
        "` must hold levels of the training set (",
        paste(xlevels[[nm]], collapse = ", "),
        "); received ",
        paste(new_levels, collapse = ", "),
        ".\nThe ",
        algorithm,
        " model has no coefficient for another level.",
        class = c("rtemis_value_error", "rtemis_data_error")
      )
    }
  }
  invisible(NULL)
} # /rtemis::check_training_levels


# %% check_complete_predictors ----
#' Require complete cases for an algorithm that takes no missing predictor
#'
#' Applies to an algorithm that refuses missing values in training
#' (`algorithm_allows_missing()`), and to a survival forest. The predictors are
#' checked as the algorithm receives them, before its own preprocessing: one-hot
#' encoding codes a missing factor as zeros, a combination without a missing
#' value. Some backends drop an incomplete case instead of reporting it, and
#' return fewer predictions than cases.
#'
#' @param x tabular data: Predictors, after the user's preprocessing.
#' @param algorithm Character: Algorithm name.
#' @param type Character: One of `SUPERVISED_TYPES`.
#' @param where Character: The data in the message, such as `"`newdata`"`.
#'
#' @return NULL, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_complete_predictors <- function(x, algorithm, type, where) {
  survival_forest <- algorithm == "Ranger" && identical(type, "Survival")
  if (!isFALSE(algorithm_allows_missing(algorithm)) && !survival_forest) {
    return(invisible(NULL))
  }
  incomplete <- vapply(as.data.frame(x), anyNA, logical(1L))
  if (any(incomplete)) {
    rtemis.core::abort(
      "Predictors in ",
      where,
      " must have no missing values for ",
      algorithm,
      if (survival_forest) " survival",
      "; ",
      paste0("`", names(incomplete)[incomplete], "`", collapse = ", "),
      ngettext(sum(incomplete), " has", " have"),
      " some.\nRemove the incomplete cases, or train with ",
      "`preprocessor_config = setup_SupervisedPreprocessor(impute = TRUE)`, ",
      "which imputes new data as well.",
      class = c("rtemis_missing_data", "rtemis_data_error")
    )
  }
  invisible(NULL)
} # /rtemis::check_complete_predictors


# %% check_complete_sets ----
#' Require complete validation and test sets where the algorithm needs them
#'
#' @param dat_validation Optional tabular data: Validation set with the outcome.
#' @param dat_test Optional tabular data: Test set with the outcome.
#' @param algorithm Character: Algorithm name.
#' @param type Character: One of `SUPERVISED_TYPES`.
#'
#' @return NULL, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_complete_sets <- function(dat_validation, dat_test, algorithm, type) {
  if (!is.null(dat_validation)) {
    check_complete_predictors(
      features(dat_validation),
      algorithm,
      type,
      "`dat_validation`"
    )
  }
  if (!is.null(dat_test)) {
    check_complete_predictors(
      features(dat_test),
      algorithm,
      type,
      "`dat_test`"
    )
  }
  invisible(NULL)
} # /rtemis::check_complete_sets


# %% check_standardized ----
#' Require numeric predictors that an algorithm could standardize
#'
#' The standard deviation of a constant column is 0, so centering and scaling
#' turn it into NaN. A network completes a fit on it, and can predict NaN for
#' every case.
#'
#' @param x tabular data: Complete training predictors, after the algorithm's
#' own centering and scaling.
#' @param algorithm Character: Algorithm name.
#'
#' @return NULL, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_standardized <- function(x, algorithm) {
  constant <- names(x)[vapply(as.data.frame(x), anyNA, logical(1L))]
  if (length(constant) > 0L) {
    rtemis.core::abort(
      "Numeric predictors must take more than one value for ",
      algorithm,
      ", which standardizes them; ",
      paste0("`", constant, "`", collapse = ", "),
      ngettext(length(constant), " is constant", " are constant"),
      " in the training data.\nRemove constant columns, or train with ",
      "`preprocessor_config = ",
      "setup_SupervisedPreprocessor(remove_constants = TRUE)`.",
      class = c("rtemis_value_error", "rtemis_data_error")
    )
  }
  invisible(NULL)
} # /rtemis::check_standardized


# %% check_factor_levels.class_data.frame ----
method(check_factor_levels, class_data.frame) <- function(x, y, z) {
  if (!is.null(y) || !is.null(z)) {
    index_factor <- which(sapply(x, is.factor))
    x_levels <- lapply(x[, index_factor, drop = FALSE], levels)
    if (!is.null(y)) {
      y_levels <- lapply(y[, index_factor, drop = FALSE], levels)
      if (
        !all(sapply(seq_along(x_levels), function(i) {
          identical(x_levels[[i]], y_levels[[i]])
        }))
      ) {
        rtemis.core::abort(
          "Training and validation set factor levels do not match.",
          class = c("rtemis_level_mismatch", "rtemis_data_error")
        )
      }
    }
    if (!is.null(z)) {
      z_levels <- lapply(z[, index_factor, drop = FALSE], levels)
      if (
        !all(sapply(seq_along(x_levels), function(i) {
          identical(x_levels[[i]], z_levels[[i]])
        }))
      ) {
        rtemis.core::abort(
          "Training and test set factor levels do not match.",
          class = c("rtemis_level_mismatch", "rtemis_data_error")
        )
      }
    }
  }
  invisible()
} # /method(check_factor_levels, class_data.frame)

method(check_factor_levels, class_data.table) <- function(x, y, z) {
  if (!is.null(y) || !is.null(z)) {
    index_factor <- which(sapply(x, is.factor))
    x_levels <- lapply(x[, .SD, .SDcols = index_factor], levels)
    if (!is.null(y)) {
      y_levels <- lapply(y[, .SD, .SDcols = index_factor], levels)
      if (
        !all(sapply(seq_along(x_levels), function(i) {
          identical(x_levels[[i]], y_levels[[i]])
        }))
      ) {
        rtemis.core::abort(
          "Training and validation set factor levels do not match.",
          class = c("rtemis_level_mismatch", "rtemis_data_error")
        )
      }
    }
    if (!is.null(z)) {
      z_levels <- lapply(z[, .SD, .SDcols = index_factor], levels)
      if (
        !all(sapply(seq_along(x_levels), function(i) {
          identical(x_levels[[i]], z_levels[[i]])
        }))
      ) {
        rtemis.core::abort(
          "Training and test set factor levels do not match.",
          class = c("rtemis_level_mismatch", "rtemis_data_error")
        )
      }
    }
  }
  invisible()
} # /method(check_factor_levels, class_data.table)

#' Check data ahead of supervised learning
#'
#' @param x Data frame: Training set features and outcome in the last column.
#' @param dat_validation Data frame: Validation set features and outcome in the last column.
#' @param dat_test Data frame: Test set features and outcome in the last column.
#' @param allow_missing Logical: If TRUE, allow missing values in the data.
#' @param verbosity Integer: Verbosity level.
#'
#' @return NULL, invisibly. Stops execution if checks fail.
#'
#' @author EDG
#' @keywords internal
#' @noRd
#'
#' @examples
#' res <- resample(iris)
#' iris_train <- iris[res[[1]], ]
#' iris_test <- iris[-res[[1]], ]
#' check_supervised(iris_train, dat_test = iris_test)
check_supervised <- function(
  x,
  dat_validation = NULL,
  dat_test = NULL,
  allow_missing = TRUE,
  verbosity = 1L
) {
  # if (upsample && downsample) rtemis.core::abort("Only one of upsample and downsample can be TRUE")

  if (verbosity > 0L) {
    msgstart("Checking data is ready for training...")
  }

  # Check types ----
  check_inherits(x, "data.frame")
  if (!is.null(dat_validation)) {
    check_inherits(dat_validation, "data.frame")
  }
  if (!is.null(dat_test)) {
    check_inherits(dat_test, "data.frame")
  }

  # Check dimensions ----
  ncols <- NCOL(x)
  # Since one column must be outcome, need min of 2 columns
  if (ncols < 2) {
    rtemis.core::abort(
      "Data must contain at least 1 feature and 1 outcome column.",
      class = c("rtemis_dim_error", "rtemis_data_error")
    )
  }

  # Check for non-numeric or factor features ----
  check_numeric_or_factor(features(x))
  xnames <- names(features(x))
  types <- predictor_types(features(x))
  if (!is.null(dat_validation)) {
    check_predictor_names(features(dat_validation), xnames, "`dat_validation`")
    check_predictor_types(features(dat_validation), types, "`dat_validation`")
  }
  if (!is.null(dat_test)) {
    check_predictor_names(features(dat_test), xnames, "`dat_test`")
    check_predictor_types(features(dat_test), types, "`dat_test`")
  }

  # Missing values ----
  if (anyNA(outcome(x))) {
    rtemis.core::abort(
      "Training set outcome cannot contain any missing values.",
      class = c("rtemis_missing_data", "rtemis_data_error")
    )
  }
  if (!allow_missing && anyNA(x)) {
    rtemis.core::abort(
      "Data should not contain missing values.",
      class = c("rtemis_missing_data", "rtemis_data_error")
    )
  }

  # Outcome class ----
  outcome_class <- class(x[[ncols]])
  if (inherits(x[[ncols]], "Surv")) {
    rtemis.core::abort(
      "A survival outcome must be built with `survival_outcome()`, not with ",
      "`survival::Surv()`.\nBuild it from the time and event columns: ",
      '`set_survival_outcome(dat, time = "<column>", event = "<column>")`.',
      class = c("rtemis_outcome_error", "rtemis_data_error")
    )
  }
  if (
    !inherits(
      x[[ncols]],
      c("integer", "numeric", "factor", "survival_outcome")
    )
  ) {
    rtemis.core::abort(
      "Outcome must be integer, numeric, a factor, or a survival outcome, not ",
      outcome_class[[1L]],
      ".",
      class = c("rtemis_outcome_error", "rtemis_data_error")
    )
  }
  if (!is.null(dat_validation)) {
    if (!identical(class(dat_validation[[ncols]]), outcome_class)) {
      rtemis.core::abort(
        "Training and validation outcome must be of same class.",
        class = c("rtemis_outcome_error", "rtemis_data_error")
      )
    }
  }
  if (!is.null(dat_test)) {
    if (!identical(class(dat_test[[ncols]]), outcome_class)) {
      rtemis.core::abort(
        "Training and test outcome must be of same class.",
        class = c("rtemis_outcome_error", "rtemis_data_error")
      )
    }
  }

  # Survival outcome ----
  if (is_survival_outcome(x[[ncols]])) {
    check_survival_outcome(x, dat_validation, dat_test)
  }

  # Factor levels ----
  # Check that factors across training, validation, and test contain the same levels.
  check_factor_levels(x = x, y = dat_validation, z = dat_test)

  if (verbosity > 0L) {
    msgend()
  }
  invisible()
} # /rtemis::check_supervised


# %% check_case_weights ----
#' Check case weights before anything divides by their mean
#'
#' Weighted Gram matrices, Cholesky factorizations, and weighted means assume
#' four properties: a length matching the data, finite values, no negative
#' value, and a mean above zero. Without them, these computations return a
#' wrong value or an error that does not name the weights.
#'
#' Called once from [train] so every algorithm is covered, and again from the
#' `train_()` methods whose numerics depend on it, since `train_()` is a public
#' entry point of its own.
#'
#' @param weights Optional Numeric vector: Case weights.
#' @param n Integer: Number of cases.
#' @param arg Character: Argument the weights came from.
#' @param cases Character: Name of the cases, for the message.
#'
#' @return `weights`, invisibly. Throws if any assumption is violated.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_case_weights <- function(
  weights,
  n,
  arg = "weights",
  cases = "training"
) {
  if (is.null(weights)) {
    return(invisible(weights))
  }
  if (!is.numeric(weights)) {
    rtemis.core::abort(
      "`",
      arg,
      "` must be a numeric vector, not a ",
      class(weights)[[1L]],
      ".",
      # The arguments that follow the weights are configs, which a call that
      # omits an argument name passes here.
      if (S7_inherits(weights)) {
        "\nPass each config by name, as in `preprocessor_config = `."
      },
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  if (length(weights) != n) {
    rtemis.core::abort(
      "`",
      arg,
      "` must have one value per ",
      cases,
      " case: ",
      n,
      ngettext(n, " value", " values"),
      ", not ",
      length(weights),
      ".",
      class = c("rtemis_length_error", "rtemis_input_error")
    )
  }
  if (!all(is.finite(weights))) {
    rtemis.core::abort(
      "`",
      arg,
      "` must hold finite values; ",
      sum(!is.finite(weights)),
      " of ",
      n,
      " were missing or infinite.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  if (any(weights < 0)) {
    rtemis.core::abort(
      "`",
      arg,
      "` must hold no negative value; ",
      sum(weights < 0),
      " of ",
      n,
      " were negative.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  if (all(weights == 0)) {
    rtemis.core::abort(
      "`",
      arg,
      "` must hold a value above 0; every value was 0.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  invisible(weights)
} # /rtemis::check_case_weights


# %% selects_on_validation ----
#' Whether an algorithm chooses its model on the validation set
#'
#' MLP keeps the epoch with the lowest validation loss, and LINAD the number of
#' leaves, or, with `patience`, the size at which growth stops. LightGBM and
#' XGBoost select `nrounds` within tuning, on the held-out cases of each
#' resample, and train a final model of a set size.
#'
#' @param hyperparameters `Hyperparameters` or `HyperparametersSet` object.
#'
#' @return Logical: TRUE where any configuration of the search selects.
#'
#' @author EDG
#' @keywords internal
#' @noRd
selects_on_validation <- function(hyperparameters) {
  members <- tuning_members(hyperparameters) %||% list(hyperparameters)
  any(vapply(
    members,
    function(member) {
      switch(
        member@algorithm,
        MLP = TRUE,
        LINAD = !all(candidate_values(member[["force_max_leaves"]])) ||
          !is.null(member[["patience"]]),
        FALSE
      )
    },
    logical(1L)
  ))
} # /rtemis::selects_on_validation


# %% searched_ifw ----
#' Inverse frequency weighting hyperparameters a search sets to TRUE
#'
#' @param hyperparameters `Hyperparameters` or `HyperparametersSet` object.
#'
#' @return Character: Names of the hyperparameters with TRUE among their values
#'   in any configuration of the search.
#'
#' @author EDG
#' @keywords internal
#' @noRd
searched_ifw <- function(hyperparameters) {
  members <- tuning_members(hyperparameters) %||% list(hyperparameters)
  Filter(
    function(name) {
      any(vapply(
        members,
        function(member) any(candidate_values(member[[name]]) %in% TRUE),
        logical(1L)
      ))
    },
    c("ifw", "ifw_lightgbm", "ifw_glmnet")
  )
} # /rtemis::searched_ifw


# %% check_weights_use ----
#' Check the case weights of a run against what the run does with them
#'
#' A validation set that chooses the model is weighted if the training set is,
#' so that the choice follows the objective of the fit. Leave-one-out tuning
#' scores one case per resample, where a weight cancels, and every resample
#' counts once.
#'
#' @param weights Optional Numeric: Training case weights.
#' @param weights_validation Optional Numeric: Validation case weights.
#' @param has_validation Logical: Whether the run has a validation set.
#' @param hyperparameters `Hyperparameters` or `HyperparametersSet` object.
#' @param tuner_config Optional `TunerConfig` object.
#' @param type Character: Supervised type.
#' @param verbosity Integer: Verbosity level.
#'
#' @return NULL, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_weights_use <- function(
  weights,
  weights_validation,
  has_validation,
  hyperparameters,
  tuner_config,
  type,
  verbosity = 1L
) {
  if (is.null(weights) && is.null(weights_validation)) {
    return(invisible(NULL))
  }
  if (!is.null(weights_validation) && !has_validation) {
    rtemis.core::abort(
      "`weights_validation` must come with `dat_validation`, the cases it ",
      "weights.\nPass `dat_validation`, or remove `weights_validation`.",
      class = c("rtemis_null_input", "rtemis_input_error")
    )
  }
  if (type == "Classification") {
    ifw_names <- searched_ifw(hyperparameters)
    if (length(ifw_names) > 0L) {
      rtemis.core::abort(
        "Case weights and `",
        ifw_names[[1L]],
        " = TRUE` must not be combined: inverse frequency weighting sets the ",
        "case weights.\nRemove the weights, or set `",
        ifw_names[[1L]],
        " = FALSE`.",
        class = c("rtemis_value_error", "rtemis_input_error")
      )
    }
  }
  if (has_validation && is.null(weights) != is.null(weights_validation)) {
    given <- if (is.null(weights)) "weights_validation" else "weights"
    absent <- if (is.null(weights)) "weights" else "weights_validation"
    if (selects_on_validation(hyperparameters)) {
      rtemis.core::abort(
        "`",
        given,
        "` must come with `",
        absent,
        "`: ",
        hyperparameters@algorithm,
        " chooses its model on `dat_validation`, so both sets are weighted or ",
        "neither is.\nPass `",
        absent,
        "`, with 1 for every case where its cases count equally.",
        class = c("rtemis_null_input", "rtemis_input_error")
      )
    }
  }
  # A tuning fit is given the weights of its held-out cases, which LightGBM and
  # XGBoost select `nrounds` with.
  if (
    !is.null(weights_validation) &&
      !selects_on_validation(hyperparameters) &&
      !(S7_inherits(hyperparameters, Hyperparameters) &&
        hyperparameters@tuned == TUNED_STATUS_TUNING)
  ) {
    msg0(
      "`weights_validation` has no effect: ",
      hyperparameters@algorithm,
      " does not choose its model on `dat_validation`.",
      verbosity = verbosity
    )
  }
  if (
    !is.null(weights) &&
      needs_tuning(hyperparameters) &&
      !is.null(tuner_config) &&
      tuner_config[["resampler_config"]]@type == "LOOCV"
  ) {
    rtemis.core::abort(
      "The resampler of `tuner_config` must hold out more than one case per ",
      "resample where `weights` is set, not leave-one-out: the weight of a ",
      "single held-out case cancels.\nUse `setup_KFold()`, ",
      "`setup_StratSub()`, or `setup_Bootstrap()`.",
      class = c("rtemis_unsupported_error", "rtemis_input_error")
    )
  }
  invisible(NULL)
} # /rtemis::check_weights_use


# %% check_resample_weights ----
#' Check that every resample has weighted cases to fit and to score
#'
#' @param weights Optional Numeric: Case weights of the resampled cases.
#' @param resamples List of Integer: Training indices of each resample.
#' @param held_out Logical: Whether the held-out cases are weighted too, as in
#'   tuning. The test cases of outer resampling count once each.
#'
#' @return NULL, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_resample_weights <- function(weights, resamples, held_out) {
  if (is.null(weights)) {
    return(invisible(NULL))
  }
  for (i in seq_along(resamples)) {
    sets <- c(
      training = all(weights[resamples[[i]]] == 0),
      `held-out` = held_out && all(weights[-resamples[[i]]] == 0)
    )
    if (any(sets)) {
      rtemis.core::abort(
        "Each resample must have ",
        names(sets)[sets][[1L]],
        " cases with a weight above 0; in resample ",
        i,
        " of ",
        length(resamples),
        " every weight was 0.\nRemove the cases with a weight of 0, or use ",
        "fewer resamples.",
        class = c("rtemis_value_error", "rtemis_data_error")
      )
    }
  }
  invisible(NULL)
} # /rtemis::check_resample_weights


# %% check_unsupervised_data ----
#' Check data ahead of unsupervised learning
#'
#' @param x Data frame: Features for unsupervised learning.
#' @param allow_missing Logical: If TRUE, allow missing values in the data.
#'
#' @return NULL, invisibly. Stops execution if checks fail.
#'
#' @author EDG
#' @keywords internal
#' @noRd
#'
#' @examples
#' check_unsupervised_data(iris[, -5])
check_unsupervised_data <- function(x, allow_missing = FALSE, verbosity = 1L) {
  if (verbosity > 0L) {
    msgstart("Checking unsupervised data...")
  }
  if (NCOL(x) < 2) {
    rtemis.core::abort(
      "Data must contain at least 2 columns.",
      class = c("rtemis_dim_error", "rtemis_data_error")
    )
  }
  if (any(sapply(x, function(x) !is.numeric(x)))) {
    rtemis.core::abort(
      "All columns must be numeric.",
      class = "rtemis_data_error"
    )
  }
  if (!allow_missing && anyNA(x)) {
    rtemis.core::abort(
      "Data should not contain missing values.",
      class = c("rtemis_missing_data", "rtemis_data_error")
    )
  }
  if (verbosity > 0L) {
    msgend()
  }
  invisible()
} # /rtemis::check_unsupervised_data

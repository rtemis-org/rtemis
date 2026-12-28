# metrics.R
# ::rtemis::
# 2019- EDG rtemis.org

#' Error functions
#'
#' Convenience functions for calculating loss.
#' These can be passed as arguments to learners that support custom loss functions.
#'
#' @rdname error
#' @param x Vector of True values
#' @param y Vector of predicted values
#' @param na.rm Logical: If TRUE, remove NA values before computation.
#'
#' @author EDG
#' @keywords internal
#' @noRd
mae <- function(x, y, na.rm = TRUE) {
  error <- x - y
  mean(abs(error), na.rm = na.rm)
} # /rtemis::mae

#' @rdname error
#' @keywords internal
#' @noRd
mse <- function(x, y, na.rm = TRUE) {
  error <- x - y
  mean(error^2, na.rm = na.rm)
} # /rtemis::mse

#' @rdname error
#' @keywords internal
#' @noRd
rmse <- function(x, y, na.rm = TRUE) {
  sqrt(mse(x, y, na.rm = na.rm))
} # /rtemis::rmse

#' R-squared
#'
#' @param x Float, vector: True values
#' @param y Float, vector: predicted values
#' @author EDG
#' @keywords internal
#' @noRd
rsq <- function(x, y) {
  SSE <- sum((x - y)^2)
  # Sum of Squares due to Regression (SSR) a.k.a. Explained Sum of Squares (ESS)
  # SSR <- sum((mean(x) - y)^2)
  # Total Sum of Squares (TSS or SST)
  SST <- sum((x - mean(x))^2)
  # R-squared a.k.a. Coefficient of Determination i.e. percent variance explained
  1 - (SSE / SST)
} # /rtemis::rsq


#' Log Loss for a binary classifier
#'
#' @param true_int Integer vector, {0, 1}: True labels (1 is the positive class).
#' @param predicted_prob Float, vector: predicted probabilities.
#' @param eps Float: Small value to prevent log(0).
#'
#' @author EDG
#' @keywords internal
#' @noRd
logloss <- function(true_int, predicted_prob, eps = 1e-16) {
  predicted_prob <- pmax(pmin(predicted_prob, 1 - eps), eps)
  -mean(
    true_int * log(predicted_prob) + (1 - true_int) * log(1 - predicted_prob)
  )
} # /rtemis::logloss

#' Factor harmonize
#'
#' @param reference Reference factor.
#' @param x Input factor.
#' @param verbosity Integer: Verbosity level.
#'
#' @return Factor: x with levels in the same order as reference.
#'
#' @author EDG
#'
#' @keywords internal
#' @noRd
factor_harmonize <- function(reference, x, verbosity = 1L) {
  if (!is.factor(x) || !is.factor(reference)) {
    rtemis.core::abort(
      "Inputs must be factors.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  if (!all(levels(x) == levels(reference))) {
    if (!all(levels(x) %in% levels(reference))) {
      if (verbosity > 0L) {
        msg("Levels of x:")
      }
      levels(x)
      if (verbosity > 0L) {
        msg("levels of reference:")
      }
      levels(reference)
      rtemis.core::abort(
        "Levels of two inputs do not match.",
        class = c("rtemis_level_mismatch", "rtemis_data_error")
      )
    }
    if (verbosity > 0L) {
      msg("Input factor levels are not in the same order, correcting")
    }
    x <- factor(x, levels = levels(reference))
  }
  x
} # /rtemis::factor_harmonize


#' F1 score
#'
#' Calculate the F1 score for classification:
#'
#' \deqn{F1 = 2 \frac{Recall \cdot Precision}{Recall + Precision}}{F1 = 2 * (Recall * Precision)/(Recall + Precision)}
#'
#' @param recall Float \[0, 1\]: Recall a.k.a. Sensitivity
#' @param precision Float \[0, 1\]: Precision a.k.a. Positive Predictive Value
#'
#' @author EDG
#' @keywords internal
#' @noRd
f1 <- function(precision, recall) {
  2 * (recall * precision) / (recall + precision)
} # /rtemis::f1


# auc.R
# ::rtemis::
# 2019-23 EDG rtemis.org

#' Area under the ROC Curve
#'
#' Get the Area under the ROC curve to assess classifier performance.
#'
#' @param true_int Integer vector: True labels of outcomes (e.g. c(0, 1, 1))
#' @param predicted_prob Numeric Vector: Probabilities or model scores
#' (e.g. c(.32, .75, .63), etc)
#' @param method Character {"lightAUC" "ROCR"}: Package to use.
#' @param verbosity Integer: Verbosity level.
#'
#' @return Numeric.
#'
#' @author EDG
#' @keywords internal
#' @noRd
#'
#' @examples
#' preds <- c(0.7, 0.55, 0.45, 0.25, 0.6, 0.7, 0.2)
#' labels <- 2L - as.integer(factor(c("a", "a", "a", "b", "b", "b", "b")))
#' auc(labels, preds, method = "lightAUC")
#' auc(labels, preds, method = "ROCR")
auc <- function(
  true_int,
  predicted_prob,
  method = c("lightAUC", "ROCR"),
  verbosity = 0L
) {
  # Checks ----
  method <- match.arg(method)
  check_inherits(true_int, "integer")
  check_float01inc(predicted_prob)
  # method <- match.arg(method)
  if (length(unique(true_int)) == 1) {
    return(NaN)
  }
  # Resolve backend ----
  # AUC is one optional metric computed via an optional (Suggests) backend. If
  # lightAUC cannot be loaded, ROCR is used; if neither can, AUC is NaN. An
  # unavailable metric backend does not stop model training.
  if (method == "lightAUC" && !auc_backend_available("lightAUC")) {
    if (verbosity > 0L) {
      msg("lightAUC unavailable; falling back to ROCR for AUC.")
    }
    method <- "ROCR"
  }
  if (method == "ROCR" && !auc_backend_available("ROCR")) {
    if (verbosity > 0L) {
      msg("No AUC backend available (lightAUC, ROCR); returning NA for AUC.")
    }
    return(NaN)
  }

  auc. <- if (method == "lightAUC") {
    try(lightAUC::lightAUC(probs = predicted_prob, actuals = true_int))
  } else {
    .pred <- try(ROCR::prediction(
      predicted_prob,
      true_int,
      label.ordering = NULL
    ))
    try(ROCR::performance(.pred, "auc")@y.values[[1]])
  }

  if (inherits(auc., "try-error")) {
    auc. <- NaN
  }

  if (verbosity > 0L) {
    msg("AUC =", auc.)
  }
  auc.
} # /rtemis::auc


# %% auc_backend_available ----
#' Check whether an AUC backend package can be loaded
#'
#' Thin wrapper around `requireNamespace()`. Kept as a standalone internal so
#' `auc()`'s fallback path can be exercised in tests via mocked bindings.
#'
#' @param pkg Character: Package name.
#'
#' @return Logical: `TRUE` if the namespace can be loaded.
#'
#' @author EDG
#' @keywords internal
#' @noRd
auc_backend_available <- function(pkg) {
  requireNamespace(pkg, quietly = TRUE)
} # /rtemis::auc_backend_available


#' Area under the Curve by pairwise concordance
#'
#' Get the Area under the ROC curve to assess classifier performance using pairwise concordance
#'
#' The first level of `true.labels` must be the positive class, and a higher
#' `estimated.score` must indicate that class.
#'
#' @param estimated.score Float, Vector: Probabilities or model scores
#' (e.g. c(.32, .75, .63), etc)
#' @param true.labels True labels of outcomes (e.g. c(0, 1, 1))
#' @param verbosity Integer: Verbosity level.
#'
#' @examples
#' true.labels <- factor(c("a", "a", "a", "b", "b", "b", "b"))
#' estimated.score <- c(0.7, 0.55, 0.45, 0.25, 0.6, 0.7, 0.2)
#' auc_pairs(estimated.score, true.labels, verbosity = 1L)
#'
#' @keywords internal
#' @noRd
auc_pairs <- function(estimated.score, true.labels, verbosity = 1L) {
  true.labels <- as.factor(true.labels)
  true.levels <- levels(true.labels)
  n.levels <- length(true.levels)
  if (n.levels == 2) {
    outer.diff <- outer(
      estimated.score[true.labels == true.levels[1]],
      estimated.score[true.labels == true.levels[2]],
      "-"
    )
    .auc <- mean((outer.diff > 0) + .5 * (outer.diff == 0))
  } else {
    rtemis.core::abort(
      "Multiclass AUC does not have a unique definition and is not yet implemented.",
      class = "rtemis_unsupported_error"
    )
  }
  if (verbosity > 0L) {
    msg("Positive class:", true.levels[1])
    msg("AUC =", .auc)
  }
  invisible(.auc)
} # /rtemis::auc_pairs


#' Brier_Score
#'
#' Calculate the Brier_Score for classification:
#'
#' \deqn{BS = \frac{1}{N} \sum_{i=1}^{N} (y_i - p_i)^2}{BS = 1/N * sum_{i=1}^{N} (y_i - p_i)^2}
#'
#' @param true_int Integer vector, {0, 1}: True labels
#' @param predicted_prob Numeric vector, \[0, 1\]: predicted probabilities
#'
#' @author EDG
#' @keywords internal
#' @noRd
brier_score <- function(true_int, predicted_prob) {
  true_int <- clean_int(true_int)
  check_float01inc(predicted_prob)
  mean((true_int - predicted_prob)^2)
} # /rtemis::brier_score

#' Convert labels to integers
#'
#' Convert factor labels to integers where the positive class is 1 and the negative class is 0.
#'
#' @param x Factor: True labels.
#' @param binclasspos Integer: Position of the factor level which is the positive class (binary classification only).
#'
#' @return Integer vector: 0, 1 where 1 is the positive class as defined by binclasspos.
#'
#' @author EDG
#' @keywords internal
#' @noRd
labels2int <- function(x, binclasspos = 2L) {
  stopifnot(is.factor(x))
  # Convert factor to 0, 1 where 1 is the positive class as defined by binclasspos
  if (binclasspos == 1L) {
    xi <- 2L - as.integer(x)
  } else {
    xi <- as.integer(x) - 1L
  }
  xi
} # /rtemis::labels2int

# classification_metrics() ----
#' Classification Metrics
#'
#' @details
#' `auc_method = "pROC"` is the only method that outputs an AUC when one or more
#' predicted probabilities are NA.
#'
#' @param true_labels Factor: True labels.
#' @param predicted_labels Factor: predicted values.
#' @param predicted_prob Optional Numeric vector or matrix \[0, 1\]: Predicted
#'   probabilities, one column per class. A single column is the positive
#'   class's probability and enables the probability-based metrics (AUC, Brier
#'   score); a multiclass matrix has no single score per case, so those are not
#'   computed.
#' @param binclasspos Integer: Factor level position of the positive class in binary classification.
#' @param calc_auc Logical: If TRUE, calculate AUC. Computation time grows with the number of cases.
#' @param calc_brier Logical: If TRUE, calculate Brier score.
#' @param auc_method Character: "lightAUC", "pROC", "ROCR".
#' @param sample Optional Character \{"Training", "Validation", "Test",
#'   "Calibrated Training", "Calibrated Validation", "Calibrated Test"\}: Sample
#'   the metrics describe.
#' @param verbosity Integer: Verbosity level.
#'
#' @return `ClassificationMetrics` object.
#'
#' @author EDG
#' @export
#' @examples
#' # Assume positive class is "b"
#' true_labels <- factor(c("a", "a", "a", "b", "b", "b", "b", "b", "b", "b"))
#' predicted_labels <- factor(c("a", "b", "a", "b", "b", "a", "b", "b", "b", "a"))
#' predicted_prob <- c(0.3, 0.55, 0.45, 0.75, 0.57, 0.3, 0.8, 0.63, 0.62, 0.39)
#'
#' classification_metrics(true_labels, predicted_labels, predicted_prob)
#' classification_metrics(true_labels, predicted_labels, 1 - predicted_prob, binclasspos = 1L)
classification_metrics <- function(
  true_labels,
  predicted_labels,
  predicted_prob = NULL,
  binclasspos = 2L,
  calc_auc = TRUE,
  calc_brier = TRUE,
  auc_method = "lightAUC",
  sample = NULL,
  verbosity = 0L
) {
  # Checks ----
  # The probability-based metrics take one score per case, so a multiclass
  # matrix has nothing to give them and drops out here.
  predicted_prob <- positive_prob(predicted_prob)
  n_classes <- nlevels(true_labels)

  # Check same levels in
  if (!all(levels(true_labels) == levels(predicted_labels))) {
    rtemis.core::abort(
      "True and predicted labels must have the same levels, in the same order.",
      "\n     levels(true_labels): ",
      paste(levels(true_labels), collapse = ", "),
      "\nlevels(predicted_labels): ",
      paste(levels(predicted_labels), collapse = ", "),
      class = c("rtemis_level_mismatch", "rtemis_data_error")
    )
  }

  # Positive class ----
  # For confusion table, make positive class the first factor level
  if (n_classes == 2 && binclasspos == 2L) {
    true_labels <- factor(true_labels, levels = rev(levels(true_labels)))
    predicted_labels <- factor(
      predicted_labels,
      levels = rev(levels(predicted_labels))
    )
  }
  true_levels <- levels(true_labels)

  # Levels already set so that the first level is the positive class. NULL, not
  # NA, when there is no such thing: NULL is the only "unset" value, and a bare
  # NA would make the field logical for multiclass and character for binary.
  positive_class <- if (n_classes == 2L) true_levels[1L] else NULL
  if (verbosity > 0L) {
    if (n_classes == 2) {
      msg(
        "There are two outcome classes:",
        highlight(paste(rev(true_levels), collapse = ", "))
      )
      msg("        The positive class is:", highlight(positive_class))
    } else {
      msg(
        "There are",
        n_classes,
        "classes:",
        highlight(paste(rev(true_levels), collapse = ", "))
      )
    }
  }
  # Dimension names are not set here: `ClassificationMetrics` stores the long
  # form and derives the wide table, which labels both dimensions uniformly.
  tbl <- table(true_labels, predicted_labels)

  rates <- confusion_rates(tbl)
  class <- rates[["class"]]
  overall <- rates[["overall"]]

  # Probability-based metrics ----
  if (!is.null(predicted_prob) && n_classes == 2L) {
    # Positive class has been set to first level
    true_int <- 2L - as.integer(true_labels)
    if (calc_auc) {
      overall[["auc"]] <- auc(
        true_int = true_int,
        predicted_prob = predicted_prob,
        method = auc_method
      )
    }
    if (calc_brier) {
      overall[["brier_score"]] <- brier_score(true_int, predicted_prob)
    }
    # overall[["Log loss"]] <- logloss(true_int, predicted_prob)
  }

  # Outro ----
  overall <- as.data.frame(do.call(cbind, overall))
  rownames(overall) <- NULL
  # `level` carries the outcome level each row describes. It is a column rather
  # than a row name because row names have no row-oriented JSON form: they would
  # be dropped on serialization, leaving unlabeled per-class metrics.
  class <- data.frame(level = rownames(tbl), class, row.names = NULL)

  ClassificationMetrics(
    sample = sample,
    confusion_matrix = tbl,
    overall = overall,
    class = class,
    positive_class = positive_class
  )
} # /rtemis::classification_metrics


# confusion_rates() ----
#' Metrics of a confusion matrix
#'
#' @details
#' Every total is a sum of cells. A difference of totals would leave a rounding
#' residue in place of 0 where the cells are sums of fractional case weights.
#'
#' F1 is `2 TP / (2 TP + FP + FN)`: 0 for a class that is never predicted
#' correctly, and NaN only for one absent from labels and predictions.
#'
#' @param tbl Numeric matrix: Cases, or their total weight, by class: labels in
#'   rows, predictions in columns, and the positive class first for a binary
#'   outcome.
#'
#' @return Named list: `class`, a named list of Numeric with one value per
#'   class, and `overall`, a named list of Numeric scalars.
#'
#' @author EDG
#' @keywords internal
#' @noRd
confusion_rates <- function(tbl) {
  n_classes <- nrow(tbl)
  hits <- diag(tbl)
  totals <- rowSums(tbl)
  predicted_totals <- colSums(tbl)
  # Sums over the cells outside a class: its row, its column, or both.
  outside <- function(rows, columns) {
    vapply(
      seq_len(n_classes),
      function(k) {
        sum(tbl[
          if (rows) -k else seq_len(n_classes),
          if (columns) -k else seq_len(n_classes)
        ])
      },
      numeric(1L)
    )
  }
  true_negative <- outside(rows = TRUE, columns = TRUE)

  class <- list(
    sensitivity = hits / totals,
    specificity = true_negative / outside(rows = TRUE, columns = FALSE)
  )
  class[["balanced_accuracy"]] <- .5 *
    (class[["sensitivity"]] + class[["specificity"]])
  # PPV = true positive / predicted condition positive
  class[["ppv"]] <- hits / predicted_totals
  # NPV = true negative / predicted condition negative
  class[["npv"]] <- true_negative / outside(rows = FALSE, columns = TRUE)
  class[["f1"]] <- 2 * hits / (totals + predicted_totals)
  class <- lapply(class, unname)

  overall <- if (n_classes == 2L) {
    # The positive class is the first.
    lapply(class, `[[`, 1L)
  } else {
    list(
      balanced_accuracy = mean(class[["sensitivity"]]),
      f1 = mean(class[["f1"]])
    )
  }
  overall[["accuracy"]] <- sum(hits) / sum(tbl)
  list(class = class, overall = overall)
} # /rtemis::confusion_rates


# regression_metrics() ----
#' Regression Metrics
#'
#' @param true Numeric vector: True values.
#' @param predicted Numeric vector: Predicted values.
#' @param na.rm Logical: If TRUE, remove NA values before computation.
#' @param sample Optional Character \{"Training", "Validation", "Test",
#'   "Calibrated Training", "Calibrated Validation", "Calibrated Test"\}: Sample
#'   the metrics describe.
#'
#' @return `RegressionMetrics` object.
#'
#' @author EDG
#' @export
#' @examples
#' true <- rnorm(100)
#' predicted <- true + rnorm(100, sd = 0.5)
#' regression_metrics(true, predicted)
regression_metrics <- function(
  true,
  predicted,
  na.rm = TRUE,
  sample = NULL
) {
  RegressionMetrics(
    mae = mae(true, predicted, na.rm = na.rm),
    mse = mse(true, predicted, na.rm = na.rm),
    rmse = rmse(true, predicted, na.rm = na.rm),
    rsq = rsq(true, predicted),
    sample = sample
  )
} # /rtemis::regression_metrics


# survival_metrics() ----
#' Survival Metrics
#'
#' Integrated Brier score and Harrell's concordance index of a survival
#' prediction.
#'
#' @details
#' **Integrated Brier score** is the mean squared difference between the
#' predicted survival and the observed status, averaged over time from 0 to the
#' last time of the prediction. Before the first of the prediction's times, the
#' score counts as 0: no event of the training set precedes the default times,
#' and a step curve is 1 there. Lower is better. It assesses calibration and
#' discrimination together. A case censored at or before a time has an unknown
#' status at that time, and each remaining case is weighted by the inverse
#' probability of being uncensored (Graf et al., 1999). `true_training` supplies
#' the cases that probability is estimated from.
#'
#' **Concordance** is the share of comparable pairs of cases in which the case
#' with the higher risk score has the earlier event. A pair is comparable when
#' the case with the shorter time had the event. 0.5 is the value of a score
#' unrelated to the outcome, and 1 a perfect ordering. Two equal risk scores, as
#' within a leaf of a tree, count one half.
#'
#' @param true [survival_outcome] vector: Observed outcomes.
#' @param predicted `SurvivalPrediction` object, as returned by `predict()` for
#' a survival model: Prediction for the same cases.
#' @param true_training [survival_outcome] vector: Observed outcomes of the
#' cases the model was trained on.
#' @param sample Optional Character \{"Training", "Validation", "Test"\}: Sample
#' the metrics describe.
#'
#' @return `SurvivalMetrics` object.
#'
#' @references
#' Graf E, Schmoor C, Sauerbrei W, Schumacher M (1999). Assessment and
#' comparison of prognostic classification schemes for survival data.
#' *Statistics in Medicine* 18, 2529-2545.
#'
#' Harrell FE, Califf RM, Pryor DB, Lee KL, Rosati RA (1982). Evaluating the
#' yield of medical tests. *JAMA* 247, 2543-2546.
#'
#' @author EDG
#' @export
#' @examples
#' dat <- set_survival_outcome(
#'   survival::lung[, c("time", "status", "age", "sex", "ph.ecog")] |>
#'     na.omit() |>
#'     transform(status = status == 2),
#'   time = "time",
#'   event = "status",
#'   time_unit = "days"
#' )
#' mod <- train(dat, hyperparameters = setup_CART(), verbosity = 0L)
#' survival_metrics(
#'   outcome(dat),
#'   predict(mod, features(dat)),
#'   true_training = outcome(dat)
#' )
survival_metrics <- function(true, predicted, true_training, sample = NULL) {
  check_is_survival_outcome(true, "true")
  check_is_survival_outcome(true_training, "true_training")
  check_is_S7(predicted, SurvivalPrediction)
  check_same_time_unit(true, true_training, "`true`", "`true_training`")
  if (!identical(survival_time_unit(true), predicted@time_unit)) {
    rtemis.core::abort(
      "`true` and `predicted` must have the same time unit: `true` has ",
      survival_time_unit(true) %||% "none",
      ", `predicted` has ",
      predicted@time_unit %||% "none",
      ".",
      class = c("rtemis_value_error", "rtemis_data_error")
    )
  }
  time <- survival_time(true)
  event <- survival_event(true)
  if (length(time) != length(predicted)) {
    rtemis.core::abort(
      "`true` and `predicted` must have the same cases; received ",
      length(time),
      " outcomes and ",
      length(predicted),
      " predictions.",
      class = c("rtemis_length_error", "rtemis_input_error")
    )
  }
  if (anyNA(time) || anyNA(survival_time(true_training))) {
    rtemis.core::abort(
      "`true` and `true_training` must have no missing values.",
      class = c("rtemis_missing_data", "rtemis_input_error")
    )
  }

  scored <- scored_curves(predicted, true_training)
  SurvivalMetrics(
    concordance = harrell_concordance(true, predicted@risk_score)[[1L]],
    integrated_brier_score = mean(integrated_brier_loss(
      time,
      event,
      scored[["survival"]],
      scored[["times"]],
      scored[["uncensored"]]
    )),
    horizon = scored[["horizon"]],
    time_unit = predicted@time_unit,
    sample = sample
  )
} # /rtemis::survival_metrics


# harrell_concordance() ----
#' Harrell's concordance index of a risk score
#'
#' @param true `survival_outcome` vector: Observed outcomes.
#' @param risk_score Numeric: Risk score per case; higher means an earlier
#'   expected event.
#' @param weights Optional Numeric: Case weights. A pair weighs the product of
#'   the weights of its cases.
#' @param se Logical: Whether to estimate the standard error, by the
#'   infinitesimal jackknife.
#'
#' @return Numeric vector of length 2: the estimate, `NA` without comparable
#'   pairs, and its standard error, `NA` unless requested.
#'
#' @author EDG
#' @keywords internal
#' @noRd
harrell_concordance <- function(true, risk_score, weights = NULL, se = FALSE) {
  weights <- weights %||% rep(1, length(risk_score))
  weighted <- weights > 0
  # One case makes no pair, and `concordancefit()` fails on it with `std.err`.
  if (sum(weighted) < 2L) {
    return(c(NA_real_, NA_real_))
  }
  # `reverse`: a higher score means a shorter time.
  fit <- survival::concordancefit(
    as_Surv(true)[weighted],
    risk_score[weighted],
    weights = weights[weighted],
    reverse = TRUE,
    std.err = se
  )
  estimate <- unname(fit[["concordance"]]) %||% NA_real_
  if (!is.finite(estimate)) {
    return(c(NA_real_, NA_real_))
  }
  c(estimate, if (se) sqrt(fit[["var"]]) else NA_real_)
} # /rtemis::harrell_concordance


# scored_curves() ----
#' The part of a survival prediction the Brier score covers
#'
#' Past the last time with a positive probability of being uncensored no
#' censoring weight exists.
#'
#' @param predicted `SurvivalPrediction` object.
#' @param true_training `survival_outcome` vector: Outcomes of the training
#'   cases.
#' @param weights_training Optional Numeric: Case weights of the training
#'   cases.
#'
#' @return Named list: `survival` and `times`, up to the last time with a
#'   weight; `uncensored`, the `censoring_survival()` of the training cases; and
#'   `horizon`, the last time, NULL with fewer than two times, where the
#'   integrated Brier score is undefined.
#'
#' @author EDG
#' @keywords internal
#' @noRd
scored_curves <- function(predicted, true_training, weights_training = NULL) {
  uncensored <- censoring_survival(true_training, weights = weights_training)
  defined <- uncensored(predicted@times) > 0
  times <- predicted@times[defined]
  list(
    survival = predicted@survival[, defined, drop = FALSE],
    times = times,
    uncensored = uncensored,
    horizon = if (length(times) > 1L) max(times)
  )
} # /rtemis::scored_curves


# integrated_brier_loss() ----
#' Contribution of each case to the integrated Brier score
#'
#' The integrated Brier score is the mean of these values. It has inverse
#' probability of censoring weights. The Brier score counts as 0 before the
#' first of `times`, where a step curve is 1 and a parametric curve is close to
#' 1. From there to the last time it is integrated by the trapezoidal rule, and
#' the integral is divided by the last time.
#'
#' @param time Numeric: Observed times.
#' @param event Numeric \{0, 1\}: Observed events.
#' @param survival Numeric matrix: Predicted survival, one column per time.
#' @param times Numeric: Increasing times.
#' @param uncensored Function: `censoring_survival()` output.
#'
#' @return Numeric vector, one value per case; `NA` for fewer than two times.
#'
#' @author EDG
#' @keywords internal
#' @noRd
integrated_brier_loss <- function(time, event, survival, times, uncensored) {
  if (length(times) < 2L) {
    return(rep(NA_real_, length(time)))
  }
  had_event <- outer(time, times, "<=") & event == 1
  event_free <- outer(time, times, ">")
  weight_event <- ifelse(event == 1, 1 / uncensored(time, before = TRUE), 0)
  # Finite only where used: an event after the last time can have probability 0.
  weight_event[!is.finite(weight_event)] <- 0
  weight_free <- 1 / uncensored(times)
  brier <- had_event *
    survival^2 *
    weight_event +
    t(t(event_free * (1 - survival)^2) * weight_free)
  # Trapezoidal rule: each time counts half of each interval it bounds.
  widths <- diff(times)
  share <- (c(widths, 0) + c(0, widths)) / 2
  as.numeric(brier %*% share) / times[[length(times)]]
} # /rtemis::integrated_brier_loss


# weighted_metrics() ----
#' Overall metrics of a prediction with case weights
#'
#' The metrics tuning compares combinations by. Each is the exported metric
#' with a case counted by its weight: unit weights give the unweighted value,
#' the scale of the weights has no effect, a weight of 2 counts as two cases,
#' and a weight of 0 as none. The Metrics classes hold counts of cases, so the
#' values are returned as a vector.
#'
#' @param true Factor, Numeric, or `survival_outcome` vector: Observed outcome.
#' @param predicted Factor, Numeric, or `SurvivalPrediction`: Prediction.
#' @param weights Numeric: Case weights.
#' @param predicted_prob Optional Numeric matrix: Predicted probabilities, as a
#'   `Classification` object holds them.
#' @param true_training `survival_outcome` vector: Outcomes of the training
#'   cases of a survival model.
#' @param weights_training Numeric: Case weights of the training cases, which
#'   the censoring weights are estimated with.
#'
#' @return Named Numeric: The columns of the overall metrics of the task.
#'
#' @author EDG
#' @keywords internal
#' @noRd
weighted_metrics <- function(
  true,
  predicted,
  weights,
  predicted_prob = NULL,
  true_training = NULL,
  weights_training = NULL
) {
  if (is_survival_outcome(true)) {
    scored <- scored_curves(predicted, true_training, weights_training)
    loss <- integrated_brier_loss(
      survival_time(true),
      survival_event(true),
      scored[["survival"]],
      scored[["times"]],
      scored[["uncensored"]]
    )
    return(c(
      integrated_brier_score = stats::weighted.mean(loss, weights),
      concordance = harrell_concordance(
        true,
        predicted@risk_score,
        weights = weights
      )[[1L]]
    ))
  }
  if (is.factor(true)) {
    return(weighted_classification_metrics(
      true,
      predicted,
      weights,
      predicted_prob
    ))
  }
  error <- true - predicted
  # As in `regression_metrics()`, a missing prediction leaves only R-squared
  # undefined.
  mse <- stats::weighted.mean(error^2, weights, na.rm = TRUE)
  variance <- stats::weighted.mean(
    (true - stats::weighted.mean(true, weights))^2,
    weights
  )
  c(
    mae = stats::weighted.mean(abs(error), weights, na.rm = TRUE),
    mse = mse,
    rmse = sqrt(mse),
    rsq = 1 - stats::weighted.mean(error^2, weights) / variance
  )
} # /rtemis::weighted_metrics


# weighted_classification_metrics() ----
#' @rdname weighted_metrics
#' @author EDG
#' @keywords internal
#' @noRd
weighted_classification_metrics <- function(
  true,
  predicted,
  weights,
  predicted_prob
) {
  classes <- levels(true)
  if (length(classes) == 2L) {
    # The positive class, the second level, comes first, as in
    # `classification_metrics()`.
    classes <- rev(classes)
  }
  tbl <- vapply(
    classes,
    function(column) {
      vapply(
        classes,
        function(row) sum(weights[true == row & predicted == column]),
        numeric(1L)
      )
    },
    numeric(length(classes))
  )
  out <- unlist(confusion_rates(tbl)[["overall"]])
  score <- positive_prob(predicted_prob)
  if (length(classes) == 2L && !is.null(score)) {
    positive <- true == classes[[1L]]
    out <- c(
      out,
      auc = weighted_auc(positive, score, weights),
      brier_score = stats::weighted.mean((positive - score)^2, weights)
    )
  }
  out
} # /rtemis::weighted_classification_metrics


# weighted_auc() ----
#' Area under the ROC curve with case weights
#'
#' The share of the weight of all pairs of a positive and a negative case in
#' which the positive case has the higher score. A tie counts one half, and a
#' pair weighs the product of the weights of its cases.
#'
#' @param positive Logical: Whether each case is of the positive class.
#' @param score Numeric: Score of the positive class.
#' @param weights Numeric: Case weights.
#'
#' @return Numeric scalar; NaN where a class has no weight.
#'
#' @author EDG
#' @keywords internal
#' @noRd
weighted_auc <- function(positive, score, weights) {
  by_score <- rowsum(
    cbind(positive = weights * positive, negative = weights * !positive),
    score
  )
  negative <- by_score[, "negative"]
  totals <- colSums(by_score)
  if (any(totals == 0)) {
    return(NaN)
  }
  below <- c(0, cumsum(negative)[-length(negative)])
  sum(by_score[, "positive"] * (below + negative / 2)) / prod(totals)
} # /rtemis::weighted_auc

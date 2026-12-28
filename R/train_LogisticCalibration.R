# train_LogisticCalibration.R
# ::rtemis::
# 2026- EDG rtemis.org

# %% calibration_log_odds ----
#' Log-odds of predicted probabilities, held to a finite range
#'
#' @param x Tabular data: One column of predicted probabilities.
#' @param bound Numeric (0, 0.5): Least distance from 0 and 1.
#'
#' @return Numeric vector, one value per case.
#'
#' @author EDG
#' @keywords internal
#' @noRd
calibration_log_odds <- function(x, bound) {
  check_float01inc(x[[1L]], allow_null = FALSE, arg_name = names(x)[[1L]])
  stats::qlogis(bound_probabilities(x[[1L]], bound))
} # /rtemis::calibration_log_odds


# %% train_.LogisticCalibrationHyperparameters ----
#' Train a logistic calibration model
#'
#' Fits `logit(calibrated) = intercept + slope * logit(p)` by maximum likelihood
#' on the smoothed outcomes of Platt (1999), with the slope held at 0 or above.
#'
#' The likelihood is concave in the two parameters. Where its maximum has a
#' negative slope, the constrained maximum therefore has slope 0, and its
#' intercept is the log-odds of the mean outcome.
#'
#' @param hyperparameters `LogisticCalibrationHyperparameters` object: make
#' using [setup_LogisticCalibration].
#' @param x tabular data: Training set: one column of predicted probabilities
#' and a binary outcome.
#' @param weights Must be NULL.
#' @param dat_validation Not used.
#' @param weights_validation Optional Numeric vector: Not used.
#' @param verbosity Integer: If > 0, print messages.
#'
#' @return List with `model`, a `LogisticCalibrationModel` object, and
#' `preprocessor`, NULL.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(train_, LogisticCalibrationHyperparameters) <- function(
  hyperparameters,
  x,
  weights = NULL,
  dat_validation = NULL,
  weights_validation = NULL,
  execution_config = setup_FutureExecution(),
  verbosity = 1L
) {
  # Data ----
  check_supervised(x = x, allow_missing = FALSE, verbosity = verbosity)
  if (NCOL(x) != 2L) {
    rtemis.core::abort(
      "LogisticCalibration requires a single predictor, the predicted ",
      "probability of the positive class; received ",
      NCOL(x) - 1L,
      ".",
      class = c("rtemis_dim_error", "rtemis_data_error")
    )
  }
  if (!is.null(weights)) {
    rtemis.core::abort(
      "LogisticCalibration does not support weights.",
      class = "rtemis_unsupported_error"
    )
  }
  y <- outcome(x)
  if (nlevels(y) != 2L) {
    rtemis.core::abort(
      "LogisticCalibration does not support multiclass classification.",
      class = "rtemis_unsupported_error"
    )
  }
  positive <- as.integer(y) == 2L
  bound <- probability_bound(length(y))
  log_odds <- calibration_log_odds(features(x), bound)

  # Model ----
  target <- ifelse(
    positive,
    (sum(positive) + 1) / (sum(positive) + 2),
    1 / (sum(!positive) + 2)
  )
  coefficients <- c(stats::qlogis(mean(target)), 0)
  constant <- length(unique(log_odds)) == 1L
  if (!constant) {
    # quasibinomial() has the estimates of binomial() and accepts the fractional
    # outcomes without a warning.
    fit <- stats::glm.fit(
      x = cbind(1, log_odds),
      y = target,
      family = stats::quasibinomial(),
      control = stats::glm.control(maxit = 100L)
    )
    if (!fit[["converged"]] || !all(is.finite(fit[["coefficients"]]))) {
      rtemis.core::abort(
        "The logistic calibration did not converge.\n",
        "Use more calibration cases, or `setup_Isotonic()`.",
        class = "rtemis_runtime_error"
      )
    }
    if (fit[["coefficients"]][[2L]] > 0) {
      coefficients <- unname(fit[["coefficients"]])
    }
  }
  if (coefficients[[2L]] == 0) {
    warn(
      "The calibrated probability is the same for every case, ",
      signif(stats::plogis(coefficients[[1L]]), 3L),
      ", because ",
      if (constant) {
        "the predicted probabilities of the calibration cases are all equal."
      } else {
        "higher predicted probabilities do not go with more cases of the positive class among the calibration cases."
      },
      use_warning = TRUE
    )
  }
  list(
    model = LogisticCalibrationModel(
      intercept = coefficients[[1L]],
      slope = coefficients[[2L]],
      bound = bound
    ),
    preprocessor = NULL
  )
} # /rtemis::train_.LogisticCalibrationHyperparameters


# %% predict_super.LogisticCalibrationModel ----
#' Predict from a logistic calibration model
#'
#' @param model `LogisticCalibrationModel` object.
#' @param newdata tabular data: One column of predicted probabilities.
#' @param type Not used.
#'
#' @return Numeric vector: Calibrated probability of the positive class.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(predict_super, LogisticCalibrationModel) <- function(
  model,
  newdata,
  type = NULL,
  execution_config = NULL,
  verbosity = 0L
) {
  stats::plogis(
    model@intercept + model@slope * calibration_log_odds(newdata, model@bound)
  )
} # /rtemis::predict_super.LogisticCalibrationModel


# %% varimp_super.LogisticCalibrationModel ----
#' Variable importance of a logistic calibration model
#'
#' @param model `LogisticCalibrationModel` object.
#'
#' @return NULL: the model has one predictor.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(varimp_super, LogisticCalibrationModel) <- function(model) {
  NULL
} # /rtemis::varimp_super.LogisticCalibrationModel

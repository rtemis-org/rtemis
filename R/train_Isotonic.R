# train_Isotonic.R
# ::rtemis::
# 2025- EDG rtemis.org

# %% train_.IsotonicHyperparameters ----
#' Train an Isotonic model
#'
#' @details
#' Used primarily for calibration of classification models. Binary
#' classification requires a non-decreasing relationship: higher values of `x`
#' correspond to the positive class, coded `1`.
#'
#' @param hyperparameters `IsotonicHyperparameters` object: make using [setup_Isotonic].
#' @param x tabular data: Training set. Only a single predictor is allowed.
#' @param weights Not used.
#' @param dat_validation Not used.
#' @param weights_validation Optional Numeric vector: Not used.
#' @param verbosity Integer: If > 0, print messages.
#'
#' @return Object of class `stepfun`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(train_, IsotonicHyperparameters) <- function(
  hyperparameters,
  x,
  weights = NULL,
  dat_validation = NULL,
  weights_validation = NULL,
  execution_config = setup_FutureExecution(),
  verbosity = 1L
) {
  # Data ----
  check_supervised(
    x = x,
    allow_missing = FALSE,
    verbosity = verbosity
  )
  if (NCOL(x) > 2) {
    rtemis.core::abort(
      "Isotonic requires a single predictor.",
      class = c("rtemis_dim_error", "rtemis_data_error")
    )
  }

  if (!is.null(weights)) {
    rtemis.core::abort(
      "Isotonic does not support weights.",
      class = "rtemis_unsupported_error"
    )
  }

  type <- supervised_type(x)
  if (type == "Classification") {
    n_classes <- nlevels(outcome(x))
    if (n_classes > 2L) {
      rtemis.core::abort(
        "Isotonic does not support multiclass classification.",
        class = "rtemis_unsupported_error"
      )
    }
    # Assuming binclasspos = 2L
    y <- as.numeric(x[[2]]) - 1
  } else {
    y <- x[[2]]
    n_classes <- NA_integer_
  }

  # Model ----
  ir <- isoreg(cbind(x[[1]], y))
  # Isotonic regression on a 0/1 outcome returns the mean of each level block,
  # so a block whose cases share a label is fitted at exactly 0 or 1: a claim of
  # certainty, and an infinite log loss for a single case whose label disagrees.
  # The bound moves a fitted value by less than the spacing between adjacent
  # block means, so the order of the cases stays the same. A regression outcome
  # is on its own scale and is not bounded.
  if (type == "Classification") {
    ir[["yf"]] <- bound_probabilities(
      ir[["yf"]],
      probability_bound(NROW(x))
    )
  }
  model <- as.stepfun(ir)
  check_inherits(model, "stepfun")
  list(model = model, preprocessor = NULL)
} # /rtemis::train_.IsotonicHyperparameters


# %% predict_super.class_stepfun ----
#' Predict from Isotonic model
#'
#' @param model Isotonic model.
#' @param newdata data.frame or similar: Data to predict on.
#' @param type Not used.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(predict_super, class_stepfun) <- function(
  model,
  newdata,
  type = NULL,
  execution_config = NULL,
  verbosity = 0L
) {
  model(newdata[[1]])
} # /rtemis::predict_super.class_stepfun


# %% varimp_super.class_stepfun ----
#' Get coefficients from Isotonic model
#'
#' @param model Isotonic model.
#'
#' @keywords internal
#' @noRd
method(varimp_super, class_stepfun) <- function(model) {
  NULL
} # /rtemis::varimp_super.class_stepfun


# %% explain_super.class_stepfun ----
#' The whole deviation from the baseline, for a one-predictor model
#'
#' Isotonic regression takes a single predictor, so there is one player and the
#' Shapley value is the entire deviation from the baseline: `phi = f(x) - E[f]`.
#' No coalition exists to enumerate, and additivity is the definition rather
#' than a check.
#'
#' A step function has no link, so for a classification the contributions
#' decompose the predicted **probability** directly -- as they do for CART and
#' NNLS.
#'
#' @param model `stepfun` object.
#' @param newdata tabular data: Cases to explain; one column.
#' @param background tabular data: Reference cases.
#' @param estimator Character: Resolved estimator.
#' @param perturbation Character: Resolved value function.
#' @param scale Character: Scale the contributions are additive on.
#' @param type Character: "Regression" or "Classification".
#' @param verbosity Integer: Verbosity level.
#'
#' @return List with `phi`, `baseline`, `predicted` and `exact`.
#'
#' @keywords internal
#' @noRd
method(explain_super, class_stepfun) <- function(
  model,
  newdata,
  background,
  estimator,
  perturbation,
  scale,
  type,
  verbosity = 0L
) {
  if (!identical(estimator, "Isotonic")) {
    rtemis.core::abort(
      "Isotonic's explain_super() computes Isotonic, not ",
      estimator,
      ".",
      class = c("rtemis_unsupported_error", "rtemis_input_error")
    )
  }
  shap_require_background(background, "Isotonic")
  newdata <- as.data.frame(newdata)
  if (ncol(newdata) != 1L) {
    rtemis.core::abort(
      "Isotonic explains a single predictor; got ",
      ncol(newdata),
      ".",
      class = c("rtemis_dim_error", "rtemis_data_error")
    )
  }
  predicted <- as.numeric(predict_super(
    model = model,
    newdata = newdata,
    type = type
  ))
  baseline <- mean(as.numeric(predict_super(
    model = model,
    newdata = as.data.frame(background),
    type = type
  )))
  list(
    phi = list(matrix(
      predicted - baseline,
      ncol = 1L,
      dimnames = list(NULL, names(newdata))
    )),
    baseline = baseline,
    predicted = matrix(predicted, ncol = 1L),
    exact = TRUE
  )
} # /rtemis::explain_super.class_stepfun

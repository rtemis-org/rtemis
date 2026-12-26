# train_AFT.R
# ::rtemis::
# 2026- EDG rtemis.org

# https://cran.r-project.org/package=survival

# %% train_.AFTHyperparameters ----
#' Train an accelerated failure time model
#'
#' Train a parametric accelerated failure time model using `survival::survreg`.
#'
#' @param hyperparameters `AFTHyperparameters` object: make using [setup_AFT].
#' @param x tabular data: Training set, with a survival outcome.
#' @param weights Numeric vector: Case weights.
#' @param dat_validation Optional tabular data: Not used for AFT.
#' @param verbosity Integer: If > 0, print messages.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(train_, AFTHyperparameters) <- function(
  hyperparameters,
  x,
  weights = NULL,
  dat_validation = NULL,
  execution_config = setup_FutureExecution(),
  verbosity = 1L
) {
  # Dependencies ----
  check_dependencies("survival")

  # Hyperparameters ----
  # Hyperparameters must be either untunable or frozen by `train`.
  if (needs_tuning(hyperparameters)) {
    rtemis.core::abort(
      "Hyperparameters must be fixed - use train() instead.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }

  # Data ----
  check_supervised(x = x, allow_missing = FALSE, verbosity = verbosity)
  check_algorithm_task("AFT", supervised_type(x))
  y <- outcome(x)
  x <- as.data.frame(x)
  x[[NCOL(x)]] <- as_Surv(y)

  # Train ----
  model <- survival::survreg(
    as.formula(make_formula(x)),
    data = x,
    weights = weights %||% rep(1, NROW(x)),
    dist = hyperparameters[["distribution"]]
  )
  check_inherits(model, "survreg")
  if (!all(is.finite(c(model[["scale"]], model[["linear.predictors"]])))) {
    rtemis.core::abort(
      "The AFT model did not converge to finite estimates.\n",
      "Use fewer predictors, or a regularized model with `setup_GLMNET()`.",
      class = "rtemis_runtime_error"
    )
  }
  list(model = model, preprocessor = NULL)
} # /rtemis::train_.AFTHyperparameters


# %% survival_super.class_survreg ----
#' Survival prediction from an accelerated failure time model
#'
#' The linear predictor is computed from the design matrix, with an aliased term
#' contributing nothing, as in `predict.glm()`. `predict.survreg()` returns `NA`
#' for every case where any coefficient is aliased, which a fold without cases
#' of one factor level produces.
#'
#' @param model `survreg` object.
#' @param newdata tabular data: Cases to predict.
#' @param times Numeric: Times to predict survival at.
#'
#' @return `SurvivalPrediction` object.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(survival_super, class_survreg) <- function(
  model,
  newdata,
  times,
  execution_config = NULL,
  verbosity = 0L
) {
  check_training_levels(newdata, model[["xlevels"]], "AFT")
  predictors <- stats::delete.response(stats::terms(model))
  design <- stats::model.matrix(
    predictors,
    stats::model.frame(
      predictors,
      as.data.frame(newdata),
      na.action = stats::na.fail,
      xlev = model[["xlevels"]]
    ),
    contrasts.arg = model[["contrasts"]]
  )
  coefficients <- stats::coef(model)
  coefficients[is.na(coefficients)] <- 0
  accelerated_failure_prediction(
    algorithm = "AFT",
    location = design %*% coefficients,
    scale = model[["scale"]],
    error = switch(
      model[["dist"]],
      weibull = ,
      exponential = "extreme",
      lognormal = "normal",
      loglogistic = "logistic"
    ),
    times = times
  )
} # /rtemis::survival_super.class_survreg


# %% varimp_super.class_survreg ----
#' Get coefficients from an accelerated failure time model
#'
#' @param model `survreg` object.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(varimp_super, class_survreg) <- function(model) {
  coefficients <- stats::coef(model)
  coefficients <- coefficients[names(coefficients) != "(Intercept)"]
  VariableImportance(
    measures = list(
      Coefficient = importance_measure(
        names(coefficients),
        unname(coefficients),
        kind = "coefficient",
        signed = TRUE,
        scale_dependent = TRUE,
        direction = "absolute",
        description = paste0(
          "Estimated coefficient of each model term, excluding the intercept, ",
          "on the logarithm of time, per unit of the term as the model ",
          "received it. A positive coefficient lengthens the time to event."
        )
      )
    )
  )
} # /rtemis::varimp_super.class_survreg

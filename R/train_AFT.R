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
#' @param weights_validation Optional Numeric vector: Not used.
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
  weights_validation = NULL,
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
  y <- outcome(x)
  check_model_matrix_names(features(x))
  x <- as.data.frame(x)
  x[[NCOL(x)]] <- as_Surv(y)

  # Train ----
  model <- survreg_converged(
    as.formula(make_formula(x)),
    data = x,
    weights = weights %||% rep(1, NROW(x)),
    distribution = hyperparameters[["distribution"]]
  )
  if (
    is.null(model) ||
      !all(is.finite(c(model[["scale"]], model[["linear.predictors"]])))
  ) {
    rtemis.core::abort(
      "The AFT model did not converge to finite estimates.\n",
      "Use fewer predictors, or a regularized model with `setup_GLMNET()`.",
      class = "rtemis_runtime_error"
    )
  }
  list(model = model, preprocessor = NULL)
} # /rtemis::train_.AFTHyperparameters


# %% survreg_converged ----
#' Fit an accelerated failure time model that converges
#'
#' `survival::survreg()` takes its start values from the times without regard to
#' censoring. With few events its scale can fall to 0, with a warning or without
#' one, and the log-likelihood it reports is then not that of its estimates. Such
#' a fit is repeated from the estimates of the exponential model.
#'
#' @param formula Formula: Outcome and predictors.
#' @param data data.frame: Training set, with the `Surv` outcome last.
#' @param weights Numeric vector: Case weights.
#' @param distribution Character: Distribution of the time to event.
#'
#' @return `survreg` object, or NULL where neither fit converges.
#'
#' @author EDG
#' @keywords internal
#' @noRd
survreg_converged <- function(formula, data, weights, distribution) {
  # `survreg()` evaluates `weights` in the environment of the formula, which the
  # model keeps.
  environment(formula) <- list2env(
    list(weights = weights),
    parent = globalenv()
  )
  times <- data[[NCOL(data)]]
  # NULL for a fit that did not converge. Any other warning reaches the user.
  fit <- function(distribution, init = NULL) {
    converged <- TRUE
    model <- withCallingHandlers(
      survival::survreg(
        formula,
        data = data,
        weights = weights,
        dist = distribution,
        init = init
      ),
      warning = function(w) {
        if (grepl("did not converge", conditionMessage(w), fixed = TRUE)) {
          converged <<- FALSE
          invokeRestart("muffleWarning")
        }
      }
    )
    check_inherits(model, "survreg")
    attained <- aft_log_likelihood(model, times, weights)
    if (converged && isTRUE(all.equal(model[["loglik"]][[2L]], attained))) {
      model
    }
  }
  model <- fit(distribution)
  if (!is.null(model) || distribution == "exponential") {
    return(model)
  }
  start <- fit("exponential")
  if (is.null(start)) {
    return(NULL)
  }
  coefficients <- stats::coef(start)
  # An aliased term has no estimate and contributes nothing.
  coefficients[is.na(coefficients)] <- 0
  # The last start value is the logarithm of the scale, with the highest
  # likelihood at these coefficients.
  start[["dist"]] <- distribution
  log_scale <- stats::optimize(
    function(log_scale) {
      start[["scale"]] <- exp(log_scale)
      max(aft_log_likelihood(start, times, weights), -.Machine[["double.xmax"]])
    },
    interval = c(-5, 3),
    maximum = TRUE
  )[["maximum"]]
  fit(distribution, init = c(coefficients, log_scale))
} # /rtemis::survreg_converged


# %% aft_log_likelihood ----
#' Log-likelihood of an accelerated failure time model
#'
#' @param model `survreg` object.
#' @param y `Surv` object: Right-censored training outcome.
#' @param weights Numeric vector: Case weights.
#'
#' @return Numeric scalar: Log-likelihood of the estimates of `model`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
aft_log_likelihood <- function(model, y, weights) {
  log_time <- log(y[, 1L])
  event <- y[, 2L] == 1
  scale <- model[["scale"]]
  z <- (log_time - model[["linear.predictors"]]) / scale
  # Logarithms of the density and of the survival function of the error.
  error <- switch(
    model[["dist"]],
    weibull = ,
    exponential = list(density = z - exp(z), survival = -exp(z)),
    lognormal = list(
      density = stats::dnorm(z, log = TRUE),
      survival = stats::pnorm(z, lower.tail = FALSE, log.p = TRUE)
    ),
    loglogistic = list(
      density = stats::dlogis(z, log = TRUE),
      survival = stats::plogis(z, lower.tail = FALSE, log.p = TRUE)
    )
  )
  sum(
    weights *
      ifelse(
        event,
        error[["density"]] - log(scale) - log_time,
        error[["survival"]]
      )
  )
} # /rtemis::aft_log_likelihood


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


# %% explain_super.class_survreg ----
#' LinearSHAP contributions from an accelerated failure time model
#'
#' The location of log time is linear in the features, so `phi_j = -beta_j *
#' (x_j - E[x_j])` is exact. The coefficients are negated, so that the
#' contributions sum to the risk score, the negative location of log time, and a
#' positive one raises the risk.
#'
#' @param model `survreg` object.
#' @param newdata tabular data: Cases to explain.
#' @param background tabular data: Reference cases.
#' @param estimator Character: Resolved estimator.
#' @param perturbation Character: Resolved value function.
#' @param scale Character: Scale the contributions are additive on.
#' @param type Character: "Survival".
#' @param verbosity Integer: Verbosity level.
#'
#' @return List with `phi`, `baseline`, `predicted`, and `exact`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(explain_super, class_survreg) <- function(
  model,
  newdata,
  background,
  estimator,
  perturbation,
  scale,
  type,
  verbosity = 0L
) {
  check_shap_linear(estimator, perturbation, "AFT")
  shap_require_background(background, "LinearSHAP")
  check_training_levels(newdata, model[["xlevels"]], "AFT")
  check_training_levels(background, model[["xlevels"]], "AFT")
  model_matrix_shap(
    newdata = newdata,
    background = background,
    formula_terms = stats::delete.response(stats::terms(model)),
    coefficients = matrix(-stats::coef(model), ncol = 1L),
    # The risk score that `predict()` reports, which counts an aliased term as 0.
    margin_fn = function(design) {
      survival_risk(model, newdata)
    },
    xlev = model[["xlevels"]],
    contrasts.arg = model[["contrasts"]],
    label = "LinearSHAP"
  )
} # /rtemis::explain_super.class_survreg

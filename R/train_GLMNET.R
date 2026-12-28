# train_GLMNET.R
# ::rtemis::
# 2025- EDG rtemis.org

# %% glmnet_design_matrix ----
#' Design matrix passed to glmnet
#'
#' glmnet takes a numeric matrix, so factors are expanded to dummy variables.
#' `penalty_factor` needs one entry per *expanded* column, which is why its
#' length cannot be declared as `data_bound = "n_features"` - the expanded
#' width exceeds the feature count whenever a factor is present.
#'
#' The columns follow the order of a factor's levels, and glmnet matches them to
#' its coefficients by position alone. New data is therefore expanded with the
#' levels and contrasts of the training data (`coding`).
#'
#' @param x tabular data: Predictors.
#' @param coding Optional list: `coding` attribute of the training data's
#'   matrix. NULL codes each factor by its own levels.
#'
#' @return Numeric matrix with one row per row of `x`, `NA` where a predictor is
#'   missing. Attribute `coding` holds the levels (`xlevels`) and contrasts
#'   (`contrasts`) of the factors.
#'
#' @author EDG
#' @keywords internal
#' @noRd
glmnet_design_matrix <- function(x, coding = NULL) {
  x <- as.data.frame(x)
  xlevels <- coding[["xlevels"]]
  check_training_levels(x, xlevels, "GLMNET")
  frame <- stats::model.frame(
    ~.,
    x,
    na.action = stats::na.pass,
    xlev = xlevels
  )
  design <- stats::model.matrix(
    stats::terms(frame),
    frame,
    contrasts.arg = coding[["contrasts"]]
  )
  check_expanded_names(colnames(design))
  structure(
    design[, -1L, drop = FALSE],
    coding = list(
      xlevels = xlevels %||% lapply(Filter(is.factor, x), levels),
      contrasts = attr(design, "contrasts")
    )
  )
} # /rtemis::glmnet_design_matrix


# %% fit_by_name ----
#' Call a fitting function with arguments the call names by symbol
#'
#' A fitting function stores its matched call in the model. `do.call()` puts the
#' values of the arguments into that call, so that the model, and each saved copy
#' of it, holds the training data a second time.
#'
#' @param fun Call: Quoted name of the function.
#' @param args Named list: Arguments.
#'
#' @return Output of the function.
#'
#' @author EDG
#' @keywords internal
#' @noRd
fit_by_name <- function(fun, args) {
  symbols <- lapply(stats::setNames(nm = names(args)), as.name)
  eval(as.call(c(fun, symbols)), list2env(args, parent = baseenv()))
} # /rtemis::fit_by_name


# %% glmnet_at_lambda ----
#' Fit glmnet at one penalty
#'
#' A coordinate descent that starts from zero coefficients can diverge at a
#' small penalty, and glmnet then returns a model without predictors. Starting
#' from the solution of the next larger penalty converges, so such a fit is
#' repeated along the path of larger penalties, of which the last solution is
#' kept.
#'
#' A Cox model takes the path at once: `glmnet::glmnet()` can report that a fit
#' from zero coefficients converged when its solution is far from the optimum.
#'
#' @param fit_args Named list: Arguments of `glmnet::glmnet()` except `lambda`.
#' @param lambda Numeric scalar: Penalty.
#'
#' @return `glmnet` object with one solution, at `lambda`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
glmnet_at_lambda <- function(fit_args, lambda) {
  # The outcome of the fit is read from the model, and a failure raises an
  # error. Any other warning of glmnet reaches the user.
  fit <- function(lambda) {
    withCallingHandlers(
      fit_by_name(
        quote(glmnet::glmnet),
        c(fit_args, if (!is.null(lambda)) list(lambda = lambda))
      ),
      warning = function(w) {
        if (
          grepl(
            "Convergence for|empty model has been returned",
            conditionMessage(w)
          )
        ) {
          invokeRestart("muffleWarning")
        }
      }
    )
  }
  reached <- function(model) {
    length(model[["lambda"]]) > 0L &&
      isTRUE(all.equal(min(model[["lambda"]]), lambda))
  }
  if (!identical(fit_args[["family"]], "cox")) {
    model <- fit(lambda)
    check_inherits(model, "glmnet")
    if (model[["jerr"]] == 0L && reached(model)) {
      return(model)
    }
  }
  path <- fit(NULL)[["lambda"]]
  model <- fit(c(path[path > lambda], lambda))
  check_inherits(model, "glmnet")
  if (model[["jerr"]] != 0L || !reached(model)) {
    rtemis.core::abort(
      "GLMNET did not converge at `lambda` = ",
      format(lambda),
      ".\nUse a larger `lambda`, or let `lambda = NULL` choose one.",
      class = "rtemis_runtime_error"
    )
  }
  last_glmnet_solution(model)
} # /rtemis::glmnet_at_lambda


# %% check_cox_solution ----
#' Refuse a Cox solution of glmnet that diverged
#'
#' `glmnet::glmnet()` can return a diverged solution without an error or a
#' warning. The fraction of the null deviance that a solution explains lies in
#' \[0, 1\], and a diverged solution leaves that range.
#'
#' @param model `glmnet` or `cv.glmnet` object of the family "cox". A
#' `cv.glmnet` object is checked at `lambda.1se`, the penalty it predicts at.
#'
#' @return `model`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_cox_solution <- function(model) {
  if (inherits(model, "cv.glmnet")) {
    lambda <- model[["lambda.1se"]]
    explained <- model[["glmnet.fit"]][["dev.ratio"]][
      match(lambda, model[["glmnet.fit"]][["lambda"]])
    ]
  } else {
    lambda <- model[["lambda"]]
    explained <- model[["dev.ratio"]]
  }
  if (!isTRUE(explained > -1e-8 && explained < 1 + 1e-8)) {
    rtemis.core::abort(
      "The Cox model of GLMNET diverged at `lambda` = ",
      format(lambda),
      ".\nUse a larger `lambda`, or remove predictors that few events inform.",
      class = "rtemis_runtime_error"
    )
  }
  invisible(model)
} # /rtemis::check_cox_solution


# %% last_glmnet_solution ----
#' Keep the last solution of a glmnet path
#'
#' @param model `glmnet` object.
#'
#' @return `glmnet` object with the solution at the smallest penalty.
#'
#' @author EDG
#' @keywords internal
#' @noRd
last_glmnet_solution <- function(model) {
  k <- length(model[["lambda"]])
  last_column <- function(m) m[, k, drop = FALSE]
  for (part in intersect(c("lambda", "df", "dev.ratio"), names(model))) {
    model[[part]] <- model[[part]][k]
  }
  # A multinomial fit has one coefficient matrix and one intercept row per class.
  if (is.list(model[["beta"]])) {
    model[["beta"]] <- lapply(model[["beta"]], last_column)
    model[["a0"]] <- last_column(model[["a0"]])
    model[["dfmat"]] <- last_column(model[["dfmat"]])
  } else {
    model[["beta"]] <- last_column(model[["beta"]])
    if (!is.null(model[["a0"]])) {
      model[["a0"]] <- model[["a0"]][k]
    }
  }
  model[["dim"]][[2L]] <- 1L
  model
} # /rtemis::last_glmnet_solution


# %% validate_hyperparameters.GLMNETHyperparameters ----
#' Validate GLMNET Hyperparameters
#'
#' `penalty_factor` is bound to the design-matrix width rather than the feature
#' count, and `family` to the kind of outcome, which the `data_bound` vocabulary
#' cannot express; everything else is declarative and handled by
#' `check_data_bounds()`.
#'
#' @param hyperparameters `GLMNETHyperparameters`: Hyperparameters to check.
#' @param x tabular data: Training data.
#'
#' @return `hyperparameters`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(validate_hyperparameters, GLMNETHyperparameters) <- function(
  hyperparameters,
  x
) {
  check_data_bounds(hyperparameters, x)
  # The Cox model fits a survival outcome and nothing else.
  type <- supervised_type(x)
  family <- hyperparameters[["family"]]
  if (!is.null(family) && (type == "Survival") != (family == "cox")) {
    rtemis.core::abort(
      '`family` must be "cox" for a survival outcome and another family for ',
      'any other outcome; received "',
      family,
      '" with a ',
      tolower(type),
      " outcome.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  penalty_factor <- hyperparameters[["penalty_factor"]]
  # Only build the design matrix when there is something to check against it.
  if (!is.null(penalty_factor)) {
    n_design <- NCOL(glmnet_design_matrix(features(x)))
    if (length(penalty_factor) != n_design) {
      rtemis.core::abort(
        "`penalty_factor` must have one value per design-matrix column: expected length ",
        n_design,
        ", got ",
        length(penalty_factor),
        ". Factors are expanded to dummy variables, so this can exceed the number of features (",
        NCOL(features(x)),
        ").",
        class = c("rtemis_length_error", "rtemis_input_error")
      )
    }
  }
  invisible(hyperparameters)
} # /rtemis::validate_hyperparameters.GLMNETHyperparameters


# %% train_.GLMNETHyperparameters ----
#' Train a GLMNET model
#'
#' Train a GLMNET model using `glmnet`.
#'
#' GLMNET does not work in the presence of missing values.
#'
#' @param hyperparameters `GLMNETHyperparameters` object: make using [setup_GLMNET].
#' @param x tabular data: Training set.
#' @param weights Numeric vector: Case weights.
#' @param dat_validation tabular data: Validation set (unused).
#' @param weights_validation Optional Numeric vector: Not used.
#' @param verbosity Integer: If > 0, print messages.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(train_, GLMNETHyperparameters) <- function(
  hyperparameters,
  x,
  weights = NULL,
  dat_validation = NULL,
  weights_validation = NULL,
  execution_config = setup_FutureExecution(),
  verbosity = 1L
) {
  # Dependencies ----
  check_dependencies("glmnet")

  # Hyperparameters ----
  # Hyperparameters must be either untunable or frozen by `train`.
  if (needs_tuning(hyperparameters)) {
    rtemis.core::abort(
      "Hyperparameters must be fixed - use train() instead.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }

  # Data ----
  check_supervised(
    x = x,
    allow_missing = FALSE,
    verbosity = verbosity
  )

  # weights can't be NULL.
  if (is.null(weights)) {
    weights <- rep(1, NROW(x))
  }
  type <- supervised_type(x)
  n_classes <- if (type == "Classification") {
    nlevels(outcome(x))
  } else {
    NA_integer_
  }
  # A family the user set wins; NULL is resolved from the outcome. Written back
  # to the hyperparameters, so that the family the model was trained with
  # is among the hyperparameters `train()` adopts and the model reports.
  if (is.null(hyperparameters[["family"]])) {
    hyperparameters@family <- if (type == "Regression") {
      "gaussian"
    } else if (type == "Survival") {
      "cox"
    } else if (n_classes == 2L) {
      "binomial"
    } else {
      "multinomial"
    }
  }
  family <- hyperparameters[["family"]]

  # Train ----
  xm <- glmnet_design_matrix(features(x))
  coding <- attr(xm, "coding")
  attr(xm, "coding") <- NULL
  # penalty_factor defaults to no differential penalty. A user-supplied value
  # has its length checked by validate_hyperparameters() before tuning begins.
  if (is.null(hyperparameters[["penalty_factor"]])) {
    hyperparameters@penalty_factor <- rep(1, NCOL(xm))
    if (verbosity > 1L) {
      info("NCOL(xm): ", NCOL(xm))
      info('Updated hyperparameters[["penalty_factor"]] to all 1s.')
    }
  }
  # A Cox model has no intercept, and glmnet does not center its predictors. A
  # predictor far from 0, such as a year, then stops the descent before the
  # optimum. Centering changes no coefficient, so predictions take the
  # predictors as they are.
  fit_args <- list(
    x = if (type == "Survival") {
      sweep(xm, 2L, colMeans(xm), check.margin = FALSE)
    } else {
      xm
    },
    y = if (type == "Survival") as_Surv(outcome(x)) else outcome(x),
    family = family,
    weights = weights,
    alpha = hyperparameters[["alpha"]],
    nlambda = hyperparameters[["nlambda"]],
    standardize = hyperparameters[["standardize"]],
    penalty.factor = hyperparameters[["penalty_factor"]]
  )
  if (type == "Survival") {
    # The baseline hazard below uses the Efron treatment of ties, which must be
    # that of the partial likelihood.
    fit_args[["cox.ties"]] <- "efron"
  } else {
    # can't be NULL. A Cox model has no intercept: the baseline hazard absorbs
    # it.
    fit_args[["intercept"]] <- hyperparameters[["intercept"]]
  }
  # if lambda is NULL, use cv.glmnet to find optimal lambda
  if (is.null(hyperparameters[["lambda"]])) {
    model <- fit_by_name(quote(glmnet::cv.glmnet), fit_args)
    check_inherits(model, "cv.glmnet")
  } else {
    model <- glmnet_at_lambda(fit_args, hyperparameters[["lambda"]])
  }
  model[["rtemis_coding"]] <- coding
  if (type == "Survival") {
    check_cox_solution(model)
    model[["rtemis_baseline"]] <- baseline_hazard(
      outcome(x),
      lp = predict(model, newx = xm, type = "link")[, 1L],
      weights = weights
    )
  }
  # `hyperparameters` is returned because this method resolved values into
  # it (R copied the caller's object, so the caller cannot see them).
  # `train()` adopts them, and the fitted model reports what it used.
  list(model = model, preprocessor = NULL, hyperparameters = hyperparameters)
} # /rtemis::train_.GLMNETHyperparameters

#' Predict from GLMNET model
#'
#' @param model glmnet model.
#' @param newdata data.frame or similar: Data to predict on.
#' @param type Optional character: "Regression" or "Classification". Auto-detected if NULL.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(predict_super, class_glmnet) <- function(
  model,
  newdata,
  type = NULL,
  execution_config = NULL,
  verbosity = 0L
) {
  check_dependencies("glmnet")
  # Determine type
  # if model@classnames exists, type is Classification
  if (is.null(type)) {
    type <- if (!is.null(model[["classnames"]])) {
      "Classification"
    } else {
      "Regression"
    }
  }
  newdata <- glmnet_design_matrix(newdata, model[["rtemis_coding"]])
  if (type == "Regression") {
    predict(model, newx = newdata, type = "response")[, 1]
  } else if (type == "Classification") {
    predicted_prob <- predict(model, newx = newdata, type = "response")
    if (NCOL(predicted_prob) == 1) {
      # In binary classification, glmnet returns matrix with 1 column
      # with probabilities of second level.
      predicted_prob <- as.numeric(predicted_prob)
    }
    predicted_prob
  }
} # /rtemis::predict_super.class_glmnet

#' @keywords internal
#' @noRd
method(predict_super, class_cv.glmnet) <- function(
  model,
  newdata,
  type = NULL,
  execution_config = NULL,
  verbosity = 0L
) {
  check_dependencies("glmnet")
  # Determine type
  # if model@classnames exists, type is Classification
  if (is.null(type)) {
    type <- if (!is.null(model[["classnames"]])) {
      "Classification"
    } else {
      "Regression"
    }
  }
  newdata <- glmnet_design_matrix(newdata, model[["rtemis_coding"]])
  if (type == "Regression") {
    predict(model, newx = newdata, type = "response")[, 1]
  } else if (type == "Classification") {
    predicted_prob <- predict(model, newx = newdata, type = "response")
    if (NCOL(predicted_prob) == 1) {
      # In binary classification, glmnet returns matrix with 1 column
      # with probabilities of second level.
      predicted_prob <- as.numeric(predicted_prob)
    }
    predicted_prob
  }
} # /rtemis::predict_super.class_cv.glmnet


# %% survival_super.class_glmnet ----
#' Survival prediction from a Cox model fitted by glmnet
#'
#' Shared by the `glmnet` and `cv.glmnet` methods, which differ only in how
#' `predict()` resolves its lambda.
#'
#' @param model `glmnet` or `cv.glmnet` object with its `rtemis_baseline`.
#' @param newdata tabular data: Cases to predict.
#' @param times Numeric: Times to predict survival at.
#'
#' @return `SurvivalPrediction` object.
#'
#' @author EDG
#' @keywords internal
#' @noRd
survival_glmnet <- function(model, newdata, times) {
  check_dependencies("glmnet")
  design <- glmnet_design_matrix(newdata, model[["rtemis_coding"]])
  proportional_hazards_prediction(
    algorithm = "GLMNET",
    lp = predict(model, newx = design, type = "link")[, 1L],
    baseline = model[["rtemis_baseline"]],
    times = times
  )
} # /rtemis::survival_glmnet

method(survival_super, class_glmnet) <- function(
  model,
  newdata,
  times,
  execution_config = NULL,
  verbosity = 0L
) {
  survival_glmnet(model, newdata, times)
} # /rtemis::survival_super.class_glmnet

method(survival_super, class_cv.glmnet) <- function(
  model,
  newdata,
  times,
  execution_config = NULL,
  verbosity = 0L
) {
  survival_glmnet(model, newdata, times)
} # /rtemis::survival_super.class_cv.glmnet


# %% glmnet_slopes ----
#' Coefficients of the predictors of a glmnet fit
#'
#' `coef()` places the intercept first, where the family has one: a Cox model
#' has none, and its first coefficient is a predictor's.
#'
#' @param coefs Matrix: `coef()` output.
#'
#' @return Named numeric vector.
#'
#' @author EDG
#' @keywords internal
#' @noRd
glmnet_slopes <- function(coefs) {
  coefs <- coefs[, 1L]
  coefs[names(coefs) != "(Intercept)"]
} # /rtemis::glmnet_slopes


# %% varimp_super.class_glmnet ----
#' Get coefficients from GLMNET model
#'
#' @param model glmnet model.
#'
#' @keywords internal
#' @noRd
method(varimp_super, class_glmnet) <- function(model) {
  coefs <- coef(model)

  # In multiclass, coef(model) returns a list of coefficient matrices, one per class.
  # Not yet supported as VariableImportance.
  if (is.list(coefs)) {
    return(NULL)
  }

  if (NCOL(coefs) > 1) {
    msg("GLMNET with multiple sets of coefficients - returning first column.")
  }

  coefs <- glmnet_slopes(coefs)
  VariableImportance(
    measures = list(
      Coefficient = importance_measure(
        names(coefs),
        unname(coefs),
        kind = "coefficient",
        signed = TRUE,
        scale_dependent = TRUE,
        direction = "absolute",
        description = paste0(
          "Penalized coefficient of each predictor at the selected penalty, ",
          "excluding the intercept, per unit of the predictor as received; ",
          "glmnet reports coefficients on this scale whether or not it ",
          "standardized internally. Zero for a predictor the penalty excluded."
        )
      )
    )
  )
} # /rtemis::varimp_super.class_glmnet


# %% varimp_super.class_cv.glmnet ----
#' @keywords internal
#' @noRd
method(varimp_super, class_cv.glmnet) <- function(model) {
  coefs <- coef(model)

  # In multiclass, coef(model) returns a list of coefficient matrices, one per class.
  # Not yet supported as VariableImportance.
  if (is.list(coefs)) {
    return(NULL)
  }

  coefs <- glmnet_slopes(coefs)
  VariableImportance(
    measures = list(
      Coefficient = importance_measure(
        names(coefs),
        unname(coefs),
        kind = "coefficient",
        signed = TRUE,
        scale_dependent = TRUE,
        direction = "absolute",
        description = paste0(
          "Penalized coefficient of each predictor at the selected penalty, ",
          "excluding the intercept, per unit of the predictor as received; ",
          "glmnet reports coefficients on this scale whether or not it ",
          "standardized internally. Zero for a predictor the penalty excluded."
        )
      )
    )
  )
} # /rtemis::varimp_super.class_cv.glmnet


# %% glmnet_coefficients ----
#' Coefficients of a fitted glmnet, as a design-matrix-aligned matrix
#'
#' `coef()` returns a `(p + 1) x nlambda` sparse matrix, or a list of them --
#' one per class -- for a multinomial fit. The first column is taken because
#' that is the one `predict_super()` predicts from: a `cv.glmnet` resolves it to
#' its chosen lambda, and a `glmnet` fitted over a path leaves the first. The
#' choice is not trusted -- `linear_shap()` checks the reconstruction against
#' the model's own linear predictor.
#'
#' A Cox model has no intercept, and its intercept row is 0.
#'
#' @param model `glmnet` or `cv.glmnet` object.
#'
#' @return Numeric matrix, `(p + 1) x n_outputs`, intercept first.
#'
#' @keywords internal
#' @noRd
glmnet_coefficients <- function(model) {
  coefs <- coef(model)
  if (is.list(coefs)) {
    return(do.call(
      cbind,
      lapply(coefs, function(x) as.matrix(x)[, 1L, drop = FALSE])
    ))
  }
  coefs <- as.matrix(coefs)[, 1L, drop = FALSE]
  if ("(Intercept)" %in% rownames(coefs)) {
    coefs
  } else {
    rbind("(Intercept)" = 0, coefs)
  }
} # /rtemis::glmnet_coefficients


# %% explain_super_glmnet ----
#' LinearSHAP contributions from a glmnet
#'
#' The elastic net is linear on its link scale, so `phi_j = beta_j * (x_j -
#' E[x_j])` is exact and closed-form. Regularization shrinks the coefficients
#' and so shrinks the contributions with them: a feature the penalty zeroed
#' contributes nothing to the prediction. The link scale of a Cox model is the
#' log hazard ratio.
#'
#' The design is the one `glmnet_design_matrix()` builds for `predict_super()`,
#' with the factor coding of the training data, and its expansion is undone
#' here.
#'
#' Shared by the `glmnet` and `cv.glmnet` methods, which differ only in how
#' `coef()` resolves its lambda.
#'
#' @param model `glmnet` or `cv.glmnet` object.
#' @param newdata tabular data: Cases to explain.
#' @param background tabular data: Reference cases.
#' @param estimator Character: Resolved estimator.
#' @param perturbation Character: Resolved value function.
#' @param scale Character: Scale the contributions are additive on.
#' @param type Character: One of `SUPERVISED_TYPES`.
#' @param verbosity Integer: Verbosity level.
#'
#' @return List with `phi`, `baseline`, `predicted` and `exact`.
#'
#' @keywords internal
#' @noRd
explain_super_glmnet <- function(
  model,
  newdata,
  background,
  estimator,
  perturbation,
  scale,
  type,
  verbosity = 0L
) {
  check_shap_linear(estimator, perturbation, "GLMNET")
  shap_require_background(background, "LinearSHAP")
  xlevels <- model[["rtemis_coding"]][["xlevels"]]
  check_training_levels(newdata, xlevels, "GLMNET")
  check_training_levels(background, xlevels, "GLMNET")
  model_matrix_shap(
    newdata = newdata,
    background = background,
    formula_terms = stats::terms(~., data = as.data.frame(newdata)),
    coefficients = glmnet_coefficients(model),
    margin_fn = function(design) {
      link <- predict(model, newx = design, type = "link")
      # A multinomial fit returns cases x classes x lambdas; the first lambda is
      # the one the coefficients were read at.
      if (length(dim(link)) > 2L) {
        link <- link[,, 1L, drop = TRUE]
      }
      matrix(link, nrow = NROW(design))
    },
    xlev = xlevels,
    contrasts.arg = model[["rtemis_coding"]][["contrasts"]],
    label = "LinearSHAP"
  )
} # /rtemis::explain_super_glmnet


# %% explain_super.class_glmnet ----
#' @keywords internal
#' @noRd
method(explain_super, class_glmnet) <- explain_super_glmnet


# %% explain_super.class_cv.glmnet ----
#' @keywords internal
#' @noRd
method(explain_super, class_cv.glmnet) <- explain_super_glmnet

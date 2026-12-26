# train_XGBoost.R
# ::rtemis::
# 2026- EDG rtemis.org

# XGBoost parameters
# https://xgboost.readthedocs.io/en/stable/parameter.html

# %% XGBOOST_TASK_OBJECTIVES ----
# Objectives each task can fit. The first is the default; classification
# resolves it from the number of classes.
XGBOOST_TASK_OBJECTIVES <- list(
  Regression = c(
    "reg:squarederror",
    "reg:absoluteerror",
    "reg:pseudohubererror",
    "reg:gamma",
    "reg:tweedie",
    "count:poisson"
  ),
  Classification = c("binary:logistic", "multi:softprob"),
  Survival = "survival:aft"
)


# %% xgboost_objective ----
#' Objective of an XGBoost fit
#'
#' @param objective Optional Character: Objective set by the user.
#' @param type Character \{"Classification", "Regression", "Survival"\}: Task.
#' @param n_classes Integer: Number of outcome classes, 1 outside
#' classification.
#'
#' @return Character: Objective, set from the task where `objective` is NULL.
#'
#' @author EDG
#' @keywords internal
#' @noRd
xgboost_objective <- function(objective, type, n_classes) {
  allowed <- XGBOOST_TASK_OBJECTIVES[[type]]
  if (type == "Classification") {
    # `multi:softprob` fits two classes as well; `binary:logistic` fits only
    # two.
    allowed <- if (n_classes > 2L) "multi:softprob" else allowed
  }
  if (is.null(objective)) {
    return(allowed[[1L]])
  }
  if (!objective %in% allowed) {
    rtemis.core::abort(
      "`objective` must be ",
      if (length(allowed) > 1L) "one of ",
      paste0("\"", allowed, "\"", collapse = ", "),
      " for this outcome (",
      tolower(type),
      if (type == "Classification") paste0(" of ", n_classes, " classes"),
      "), not \"",
      objective,
      "\".\nLeave `objective` unset to set it from the outcome.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  objective
} # /rtemis::xgboost_objective


# %% xgboost_matrix ----
#' Create an `xgb.DMatrix`
#'
#' A survival outcome is an interval of time: its two bounds are equal for an
#' event, and the upper bound is infinite for a censored case.
#'
#' @param x tabular data: Predictors, factors converted to 0-based integers.
#' @param categorical Character: Names of the predictors that hold categories.
#' @param y Optional outcome: Numeric, factor, or `survival_outcome`.
#' @param weights Optional Numeric: Case weights.
#' @param n_threads Integer: Number of threads.
#'
#' @return `xgb.DMatrix`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
xgboost_matrix <- function(
  x,
  categorical = character(),
  y = NULL,
  weights = NULL,
  n_threads = 1L
) {
  data <- as.matrix(x)
  storage.mode(data) <- "double"
  args <- list(
    data = data,
    weight = weights,
    feature_types = ifelse(colnames(data) %in% categorical, "c", "q"),
    nthread = n_threads
  )
  if (is_survival_outcome(y)) {
    time <- survival_time(y)
    args[["label_lower_bound"]] <- time
    args[["label_upper_bound"]] <- ifelse(survival_event(y) == 1, time, Inf)
  } else if (is.factor(y)) {
    args[["label"]] <- as.integer(y) - 1L
  } else {
    args[["label"]] <- y
  }
  do.call(xgboost::xgb.DMatrix, args)
} # /rtemis::xgboost_matrix


# %% xgboost_best_iteration ----
#' Iteration early stopping selected
#'
#' @param model `xgb.Booster` object.
#'
#' @return Integer: Number of iterations up to the selected one; NULL for a fit
#'   without early stopping.
#'
#' @author EDG
#' @keywords internal
#' @noRd
xgboost_best_iteration <- function(model) {
  # The attribute counts iterations from 0.
  best <- xgboost::xgb.attr(model, "best_iteration")
  if (is.null(best)) NULL else as.integer(best) + 1L
} # /rtemis::xgboost_best_iteration


# %% train_.XGBoostHyperparameters ----
#' Gradient boosting with XGBoost
#'
#' @param hyperparameters `XGBoostHyperparameters` object: make using [setup_XGBoost].
#' @param x tabular data: Training set.
#' @param weights Numeric vector: Case weights.
#' @param dat_validation Optional tabular data: Validation set for early stopping.
#' @param verbosity Integer: If > 0, print messages.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(train_, XGBoostHyperparameters) <- function(
  hyperparameters,
  x,
  weights = NULL,
  dat_validation = NULL,
  execution_config = setup_FutureExecution(),
  verbosity = 1L
) {
  # Dependencies ----
  check_dependencies("xgboost")

  # Hyperparameters ----
  # Hyperparameters must be either untunable or frozen by `train`.
  if (needs_tuning(hyperparameters)) {
    rtemis.core::abort(
      "Hyperparameters must be fixed - use train() instead.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }

  # Unset `nrounds` is selected by early stopping, up to `max_nrounds`: the
  # tuner fits each cell with its held-out fold as `dat_validation` and reads
  # the selected iteration back. A set `nrounds`, from `force_nrounds` or from
  # tuning, trains exactly that many iterations.
  select_nrounds <- is.null(hyperparameters[["nrounds"]])
  if (select_nrounds) {
    hyperparameters@nrounds <- hyperparameters[["max_nrounds"]]
  }

  # Data ----
  check_supervised(
    x = x,
    dat_validation = dat_validation,
    allow_missing = TRUE,
    verbosity = verbosity
  )
  type <- supervised_type(x)
  y <- outcome(x)
  n_classes <- if (type == "Classification") nlevels(y) else 1L
  hyperparameters@objective <- xgboost_objective(
    hyperparameters[["objective"]],
    type = type,
    n_classes = n_classes
  )

  ## Preprocess & create matrices ----
  features_training <- features(x)
  features_validation <- if (!is.null(dat_validation)) features(dat_validation)
  categorical <- names(features_training)[vapply(
    features_training,
    is.factor,
    logical(1L)
  )]
  prp <- NULL
  if (length(categorical) > 0L) {
    prp <- preprocess(
      features_training,
      config = setup_Preprocessor(
        factor2integer = TRUE,
        factor2integer_startat0 = TRUE
      ),
      dat_validation = features_validation,
      verbosity = verbosity
    )
    if (is.null(dat_validation)) {
      features_training <- prp@preprocessed
    } else {
      features_training <- prp@preprocessed[["training"]]
      features_validation <- prp@preprocessed[["validation"]]
    }
  }
  n_threads <- prop(hyperparameters, "n_workers")
  evals <- list(
    training = xgboost_matrix(
      features_training,
      categorical = categorical,
      y = y,
      weights = weights,
      n_threads = n_threads
    )
  )
  if (!is.null(dat_validation)) {
    evals[["validation"]] <- xgboost_matrix(
      features_validation,
      categorical = categorical,
      y = outcome(dat_validation),
      n_threads = n_threads
    )
  }

  # Train ----
  names_xgboost <- c(
    "objective",
    "learning_rate",
    "max_depth",
    "max_leaves",
    "min_child_weight",
    "min_split_loss",
    "reg_lambda",
    "reg_alpha",
    "subsample",
    "colsample_bytree",
    "colsample_bylevel",
    "colsample_bynode",
    "grow_policy",
    "tree_method",
    "max_bin",
    "monotone_constraints",
    if (type == "Survival") {
      c("aft_loss_distribution", "aft_loss_distribution_scale")
    }
  )
  params <- hyperparameters@hyperparameters[names_xgboost]
  names(params) <- names_xgboost
  params[["nthread"]] <- n_threads
  if (identical(params[["objective"]], "multi:softprob")) {
    params[["num_class"]] <- n_classes
  }
  if (type == "Survival") {
    # Boosting starts at the geometric mean time, so the unit of time has no
    # effect on the fit. XGBoost's own start is a fixed time.
    params[["base_score"]] <- exp(stats::weighted.mean(
      log(survival_time(y)),
      weights %||% rep(1, NROW(x))
    ))
  }
  model <- xgboost::xgb.train(
    params = Filter(Negate(is.null), params),
    data = evals[["training"]],
    nrounds = hyperparameters[["nrounds"]],
    evals = evals,
    early_stopping_rounds = if (select_nrounds && !is.null(dat_validation)) {
      hyperparameters[["early_stopping_rounds"]]
    },
    verbose = max(0L, verbosity - 1L)
  )
  check_inherits(model, "xgb.Booster")
  # `train()` adopts the returned hyperparameters, so the fitted model reports
  # the objective it used.
  list(model = model, preprocessor = prp, hyperparameters = hyperparameters)
} # /rtemis::train_.XGBoostHyperparameters


# %% xgboost_predict ----
#' Predict with an XGBoost booster
#'
#' A booster fitted with early stopping predicts with the iterations up to the
#' selected one, and any other with all of them. `predict()` for an
#' `xgb.Booster` has no `type` argument and ignores one it is given.
#'
#' @param model `xgb.Booster` object.
#' @param newdata tabular data: Cases to predict, factors converted to 0-based
#' integers.
#' @param type Character \{"response", "raw", "contrib"\}: Kind of prediction.
#' @param execution_config Optional `ExecutionConfig`: Thread count.
#'
#' @return Numeric vector, or array for several classes or contributions.
#'
#' @author EDG
#' @keywords internal
#' @noRd
xgboost_predict <- function(
  model,
  newdata,
  type = "response",
  execution_config = NULL
) {
  check_inherits(model, "xgb.Booster")
  check_inherits(newdata, "data.frame")
  n_threads <- algorithm_threads(execution_config)
  # A matrix carries the thread count of its prediction.
  predictors <- xgboost::getinfo(model, "feature_name")
  is_categorical <- xgboost::getinfo(model, "feature_type") == "c"
  data <- xgboost_matrix(
    as.data.frame(newdata)[, predictors, drop = FALSE],
    categorical = predictors[is_categorical],
    n_threads = n_threads
  )
  predict(
    model,
    newdata = data,
    outputmargin = type == "raw",
    predcontrib = type == "contrib"
  )
} # /rtemis::xgboost_predict


# %% predict_super.class_xgb.Booster ----
#' Predict from XGBoost model
#'
#' @param model `xgb.Booster` object.
#' @param newdata tabular data: Data to predict on, already transformed.
#' @param type Character: Type of supervised learning.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(predict_super, class_xgb.Booster) <- function(
  model,
  newdata,
  type = NULL,
  execution_config = NULL,
  verbosity = 0L
) {
  predicted <- xgboost_predict(
    model,
    newdata,
    execution_config = execution_config
  )
  if (is.matrix(predicted)) {
    unname(predicted)
  } else {
    as.numeric(predicted)
  }
} # /rtemis::predict_super.class_xgb.Booster


# %% survival_super.class_xgb.Booster ----
#' Survival prediction from an XGBoost accelerated failure time model
#'
#' The booster predicts the location of the logarithm of time. The error
#' distribution and its scale are the hyperparameters of the fit.
#'
#' @param model `xgb.Booster` object.
#' @param newdata tabular data: Cases to predict, already transformed.
#' @param times Numeric: Times to predict survival at.
#'
#' @return `SurvivalPrediction` object.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(survival_super, class_xgb.Booster) <- function(
  model,
  newdata,
  times,
  execution_config = NULL,
  verbosity = 0L
) {
  params <- attr(model, "params", exact = TRUE)
  accelerated_failure_prediction(
    algorithm = "XGBoost",
    location = xgboost_predict(
      model,
      newdata,
      type = "raw",
      execution_config = execution_config
    ),
    scale = params[["aft_loss_distribution_scale"]],
    error = params[["aft_loss_distribution"]],
    times = times
  )
} # /rtemis::survival_super.class_xgb.Booster


# %% learning_curve_super.class_xgb.Booster ----
#' Learning curve of an XGBoost model
#'
#' One step is one boosting iteration. The training series is always present,
#' and the validation series where `dat_validation` was passed.
#'
#' @param model `xgb.Booster` object.
#'
#' @return data.frame, as `learning_curve_frame()` shapes it.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(learning_curve_super, class_xgb.Booster) <- function(model) {
  evaluations <- attr(model, "evaluation_log", exact = TRUE)
  series <- function(dataset) {
    column <- grep(paste0("^", dataset, "_"), names(evaluations))
    if (length(column) == 0L) NULL else evaluations[[column[[1L]]]]
  }
  training <- series("training")
  learning_curve_frame(
    loss_training = training,
    loss_validation = series("validation"),
    unit = "boosting iterations",
    selected = xgboost_best_iteration(model) %||% length(training)
  )
} # /rtemis::learning_curve_super.class_xgb.Booster


# %% varimp_super.class_xgb.Booster ----
#' Get variable importance from XGBoost model
#'
#' @param model `xgb.Booster` object.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(varimp_super, class_xgb.Booster) <- function(model) {
  check_inherits(model, "xgb.Booster")
  features <- xgboost::getinfo(model, "feature_name")
  best <- xgboost_best_iteration(model)
  n_trees_per_iteration <- max(1L, attr(model, "params")[["num_class"]] %||% 1L)
  # `xgb.importance()` lists only the features in a split. A model of trees
  # without a split has none.
  vi <- tryCatch(
    xgboost::xgb.importance(
      model = model,
      trees = if (!is.null(best)) seq_len(best * n_trees_per_iteration)
    ),
    error = function(e) NULL
  )
  complete <- function(column) {
    out <- numeric(length(features))
    if (!is.null(vi) && NROW(vi) > 0L) {
      out[match(vi[["Feature"]], features)] <- vi[[column]]
    }
    out
  }
  omitted <- " Predictors in no split have importance zero."
  VariableImportance(
    measures = list(
      Gain = importance_measure(
        features,
        complete("Gain"),
        kind = "split_gain",
        description = paste0(
          "Share of the total gain of all splits, over all trees, that comes ",
          "from splits on the predictor, on the training cases (xgboost).",
          omitted
        )
      ),
      Cover = importance_measure(
        features,
        complete("Cover"),
        kind = "split_cover",
        description = paste0(
          "Share of the second-order gradient statistic of the training cases ",
          "reaching split nodes, summed over all splits of all trees, that ",
          "reaches splits on the predictor (xgboost).",
          omitted
        )
      ),
      Frequency = importance_measure(
        features,
        complete("Frequency"),
        kind = "split_frequency",
        description = paste0(
          "Share of all splits, over all trees, that use the predictor ",
          "(xgboost).",
          omitted
        )
      )
    )
  )
} # /rtemis::varimp_super.class_xgb.Booster


# %% explain_super.class_xgb.Booster ----
#' TreeSHAP contributions from an XGBoost booster
#'
#' The contributions sum to the margin, before the link that `predict()`
#' applies for a binary, multiclass, or log-link objective. They are
#' path-dependent: coalitions are weighted by the training coverage recorded in
#' the trees, a conditional value function that takes no background.
#'
#' @param model `xgb.Booster` object.
#' @param newdata tabular data: Cases to explain, already transformed.
#' @param background Optional tabular data: Unused by the path-dependent
#' estimator.
#' @param estimator Character: Resolved estimator.
#' @param perturbation Character: Resolved value function.
#' @param scale Character: Scale the contributions are additive on.
#' @param type Character: "Regression" or "Classification".
#' @param verbosity Integer: Verbosity level.
#'
#' @return List with `phi`, `baseline`, `predicted` and `exact`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(explain_super, class_xgb.Booster) <- function(
  model,
  newdata,
  background,
  estimator,
  perturbation,
  scale,
  type,
  verbosity = 0L
) {
  if (!identical(estimator, "TreeSHAP")) {
    rtemis.core::abort(
      "`estimator` must be \"TreeSHAP\" for the exact explanation of an ",
      "XGBoost model, not \"",
      estimator,
      "\".",
      class = c("rtemis_unsupported_error", "rtemis_input_error")
    )
  }
  if (!identical(perturbation, "conditional")) {
    rtemis.core::abort(
      "`perturbation` must be \"conditional\" for the TreeSHAP explanation of ",
      "an XGBoost model, not \"",
      perturbation,
      "\".\nUse `setup_SHAP(perturbation = \"conditional\")`, or ",
      "`setup_SHAP(estimator = \"kernel\", perturbation = \"interventional\")`.",
      class = c("rtemis_unsupported_error", "rtemis_input_error")
    )
  }
  contrib <- xgboost_predict(model, newdata, type = "contrib")
  margin <- xgboost_predict(model, newdata, type = "raw")
  n_cases <- NROW(newdata)
  # Cases by columns for one output; cases by classes by columns for several.
  # The last column is the baseline.
  if (length(dim(contrib)) == 2L) {
    contrib <- array(
      contrib,
      dim = c(n_cases, 1L, NCOL(contrib)),
      dimnames = list(NULL, NULL, colnames(contrib))
    )
  }
  n_outputs <- dim(contrib)[[2L]]
  n_features <- dim(contrib)[[3L]] - 1L
  phi <- lapply(seq_len(n_outputs), function(k) {
    matrix(
      contrib[, k, seq_len(n_features)],
      nrow = n_cases,
      dimnames = list(NULL, names(newdata))
    )
  })
  list(
    phi = phi,
    baseline = vapply(
      seq_len(n_outputs),
      function(k) contrib[[1L, k, n_features + 1L]],
      numeric(1L)
    ),
    predicted = matrix(as.numeric(margin), ncol = n_outputs),
    exact = TRUE
  )
} # /rtemis::explain_super.class_xgb.Booster

# train_Ranger.R
# ::rtemis::
# 2025- EDG rtemis.org

# References
# https://imbs-hl.github.io/ranger/reference/ranger.html

# %% train_.RangerHyperparameters ----
#' Random Forest using Ranger
#'
#' @param hyperparameters `RangerHyperparameters`: Hyperparameters for Ranger.
#' @param x tabular data: Training data.
#' @param weights Numeric vector: Case weights.
#' @param dat_validation tabular data: Validation data (currently unused).
#' @param verbosity Integer: Verbosity level.
#'
#' @return `ranger` model object.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(train_, RangerHyperparameters) <- function(
  hyperparameters,
  x,
  weights = NULL,
  dat_validation = NULL,
  execution_config = setup_FutureExecution(),
  verbosity = 1L
) {
  # Dependencies ----
  check_dependencies("ranger")

  # Hyperparameters ----
  # Hyperparameters must be either untunable or frozen by `train`.
  if (needs_tuning(hyperparameters)) {
    rtemis.core::abort(
      "Hyperparameters must be fixed - use train() instead.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  # Data-dependent constraints (mtry, class_weights,
  # always_split_variables) are declared via `data_bound` on the properties and
  # checked by train() via validate_hyperparameters(), before tuning and again
  # before this call.

  # Data ----
  check_supervised(
    x = x,
    allow_missing = TRUE,
    verbosity = verbosity
  )
  type <- supervised_type(x)
  if (type == "Survival") {
    check_ranger_survival(hyperparameters, x)
  }
  # ranger takes class weights in the order of the outcome's levels.
  class_weights <- hyperparameters@hyperparameters[["class_weights"]]
  if (type == "Classification" && !is.null(names(class_weights))) {
    if (!setequal(names(class_weights), levels(outcome(x)))) {
      rtemis.core::abort(
        "`class_weights` names must be the outcome's levels: ",
        paste(levels(outcome(x)), collapse = ", "),
        ".",
        class = c("rtemis_value_error", "rtemis_input_error")
      )
    }
    class_weights <- class_weights[levels(outcome(x))]
  }

  # Train ----
  model <- ranger::ranger(
    formula = NULL,
    x = features(x),
    y = if (type == "Survival") as_Surv(outcome(x)) else outcome(x),
    num.trees = hyperparameters@hyperparameters[["num_trees"]],
    mtry = hyperparameters@hyperparameters[["mtry"]],
    importance = hyperparameters@hyperparameters[["importance"]],
    write.forest = hyperparameters@hyperparameters[["write_forest"]],
    probability = type == "Classification",
    min.node.size = hyperparameters@hyperparameters[["min_node_size"]],
    min.bucket = hyperparameters@hyperparameters[["min_bucket"]],
    max.depth = hyperparameters@hyperparameters[["max_depth"]],
    replace = hyperparameters@hyperparameters[["replace"]],
    sample.fraction = hyperparameters@hyperparameters[["sample_fraction"]],
    case.weights = weights,
    class.weights = if (type == "Classification") class_weights,
    splitrule = hyperparameters@hyperparameters[["splitrule"]],
    num.random.splits = hyperparameters@hyperparameters[["num_random_splits"]],
    alpha = hyperparameters@hyperparameters[["alpha"]],
    minprop = hyperparameters@hyperparameters[["minprop"]],
    poisson.tau = hyperparameters@hyperparameters[["poisson_tau"]],
    split.select.weights = hyperparameters@hyperparameters[[
      "split_select_weights"
    ]],
    always.split.variables = hyperparameters@hyperparameters[[
      "always_split_variables"
    ]],
    respect.unordered.factors = hyperparameters@hyperparameters[[
      "respect_unordered_factors"
    ]],
    scale.permutation.importance = hyperparameters@hyperparameters[[
      "scale_permutation_importance"
    ]],
    local.importance = hyperparameters@hyperparameters[["local_importance"]],
    regularization.factor = hyperparameters@hyperparameters[[
      "regularization_factor"
    ]],
    regularization.usedepth = hyperparameters@hyperparameters[[
      "regularization_usedepth"
    ]],
    keep.inbag = hyperparameters@hyperparameters[["keep_inbag"]],
    inbag = hyperparameters@hyperparameters[["inbag"]],
    holdout = hyperparameters@hyperparameters[["holdout"]],
    quantreg = hyperparameters@hyperparameters[["quantreg"]],
    time.interest = hyperparameters@hyperparameters[["time_interest"]],
    oob.error = hyperparameters@hyperparameters[["oob_error"]],
    num.threads = prop(hyperparameters, "n_workers"),
    save.memory = hyperparameters@hyperparameters[["save_memory"]],
    verbose = verbosity > 0L,
    node.stats = hyperparameters@hyperparameters[["node_stats"]],
    seed = hyperparameters@hyperparameters[["seed"]],
    na.action = hyperparameters@hyperparameters[["na_action"]]
  )
  check_inherits(model, "ranger")
  # Settings that change what the importance measures, which the fitted
  # forest does not record: ranger scales permutation importance only when
  # local importance is off, and in holdout mode computes it on the held-out
  # cases.
  hp <- hyperparameters@hyperparameters
  model[["rtemis_importance_scaled"]] <- identical(
    hp[["importance"]],
    "permutation"
  ) &&
    !isTRUE(hp[["local_importance"]]) &&
    isTRUE(hp[["scale_permutation_importance"]])
  model[["rtemis_holdout"]] <- isTRUE(hp[["holdout"]])
  model[["rtemis_gain_regularized"]] <- !is.null(hp[[
    "regularization_factor"
  ]]) &&
    any(hp[["regularization_factor"]] < 1)
  # ranger resolves these when they are unset: `mtry`, `min.node.size` and
  # `splitrule` are on the fitted forest, and unordered factors are
  # partitioned only by extratrees.
  hyperparameters <- record_backend_values(
    hyperparameters,
    list(
      mtry = as.integer(model[["mtry"]]),
      min_node_size = as.integer(model[["min.node.size"]]),
      splitrule = model[["splitrule"]],
      # ranger's terminal-node minimum: 3 in a survival forest, else 1.
      min_bucket = if (type == "Survival") 3L else 1L,
      respect_unordered_factors = if (
        identical(model[["splitrule"]], "extratrees")
      ) {
        "partition"
      } else {
        "ignore"
      }
    )
  )
  list(model = model, preprocessor = NULL, hyperparameters = hyperparameters)
} # /rtemis::train_.RangerHyperparameters

#' Predict from Ranger model
#'
#' @param model `ranger` model object.
#' @param newdata data.frame or similar: Data to predict on.
#' @param type Character: Prediction type.
#' @param verbosity Integer: Verbosity level.
#' @param ranger_type Character: Ranger prediction type.
#' @param ... Additional arguments passed to ranger predict.
#'
#' @keywords internal
#' @noRd
method(predict_super, class_ranger) <- function(
  model,
  newdata,
  type = NULL,
  execution_config = NULL,
  verbosity = 0L
) {
  check_inherits(model, "ranger")
  check_inherits(newdata, "data.frame")
  report_unseen_to_model(
    newdata,
    model[["forest"]][["covariate.levels"]],
    "Ranger",
    verbosity
  )

  # Predict ----
  # `ranger::predict()` draws its C++ seed from the R stream when none is
  # given, so an unwrapped call advances the caller's RNG by one -- and a
  # construction that predicts once per fold advances it by the fold count.
  # The caller's state is preserved around the call: ranger sees the same state
  # it would have, so the prediction is unchanged.
  predicted <- with_preserved_rng(
    predict(
      model,
      data = newdata,
      # ranger's own default reads R's `Ncpus` option, which a host can set to
      # every core; the prediction's resolved count is passed instead.
      num.threads = algorithm_threads(execution_config),
      type = "response",
      verbose = verbosity > 0L
    )
  )[["predictions"]]
  if (type == "Classification" && NCOL(predicted) == 2L) {
    # In binary classification, ranger returns matrix with 2 columns
    # with probabilities for each class
    predicted <- predicted[, 2L]
  }
  predicted
} # /rtemis::predict_super.class_ranger


# %% check_ranger_survival ----
#' Check that a survival forest can be grown
#'
#' ranger splits on missing values in every forest but a survival forest.
#'
#' @param hyperparameters `RangerHyperparameters` object.
#' @param x Tabular data: Training data, survival outcome last.
#'
#' @return NULL, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_ranger_survival <- function(hyperparameters, x) {
  incomplete <- vapply(features(x), anyNA, logical(1L))
  if (any(incomplete)) {
    rtemis.core::abort(
      "Predictors of a Ranger survival forest must have no missing values; ",
      paste0("`", names(incomplete)[incomplete], "`", collapse = ", "),
      ngettext(sum(incomplete), " has", " have"),
      " some.\nImpute them with ",
      "`preprocessor_config = setup_SupervisedPreprocessor(impute = TRUE)`, ",
      "or use CART.",
      class = c("rtemis_missing_data", "rtemis_data_error")
    )
  }
  invisible(NULL)
} # /rtemis::check_ranger_survival


# %% survival_super.class_ranger ----
#' Survival prediction from a ranger survival forest
#'
#' @param model `ranger` object.
#' @param newdata tabular data: Cases to predict.
#' @param times Numeric: Times to predict survival at.
#'
#' @return `SurvivalPrediction` object.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(survival_super, class_ranger) <- function(
  model,
  newdata,
  times,
  execution_config = NULL,
  verbosity = 0L
) {
  report_unseen_to_model(
    newdata,
    model[["forest"]][["covariate.levels"]],
    "Ranger",
    verbosity
  )
  # As in `predict_super()`: the caller's RNG state is preserved.
  predicted <- with_preserved_rng(
    predict(
      model,
      data = newdata,
      num.threads = algorithm_threads(execution_config),
      type = "response",
      verbose = verbosity > 0L
    )
  )
  event_times <- predicted[["unique.death.times"]]
  # One case comes back as a bare vector.
  as_cases <- function(x) matrix(x, ncol = length(event_times))
  survival <- as_cases(predicted[["survival"]])
  SurvivalPrediction(
    algorithm = "Ranger",
    risk_score = rowSums(as_cases(predicted[["chf"]])),
    median_time = curve_median(survival, event_times),
    survival = step_columns(survival, event_times, times),
    times = times
  )
} # /rtemis::survival_super.class_ranger


# %% quantile_super.class_ranger ----
#' Predict quantiles from a Ranger model
#'
#' A quantile regression forest keeps the training outcomes reaching each
#' terminal node, so one fitted forest answers every level and CQR needs no
#' second fit. That store is what `quantreg = TRUE` builds; without it the
#' forest holds node means and cannot answer at all, and the error names that
#' training setting.
#'
#' `keep_inbag` is not required here. It records which cases each tree was
#' grown on, which quantiles of the *training* data need and quantiles of new
#' data do not.
#'
#' @param model `ranger` model object.
#' @param newdata tabular data: Cases to predict.
#' @param quantiles Numeric (0, 1): Levels to predict, in increasing order.
#'
#' @return Numeric matrix, one row per case and one column per level.
#'
#' @keywords internal
#' @noRd
method(quantile_super, class_ranger) <- function(model, newdata, quantiles) {
  check_inherits(model, "ranger")
  check_inherits(newdata, "data.frame")
  if (is.null(model[["random.node.values"]])) {
    rtemis.core::abort(
      "This Ranger forest was not trained for quantile prediction, so it ",
      "holds node means rather than the outcomes a quantile is read from.\n",
      "Retrain with `setup_Ranger(quantreg = TRUE)`.",
      class = c("rtemis_unsupported_error", "rtemis_input_error")
    )
  }
  predicted <- with_preserved_rng(
    predict(
      model,
      data = newdata,
      num.threads = 1L,
      type = "quantiles",
      quantiles = quantiles
    )
  )[["predictions"]]
  # One level comes back as a bare vector; the caller reads columns either way.
  matrix(predicted, nrow = nrow(newdata), ncol = length(quantiles))
} # /rtemis::quantile_super.class_ranger


# %% ranger_split_criterion ----
#' The split criterion of a fitted ranger forest, as words
#'
#' @param model `ranger` object.
#'
#' @return Character.
#'
#' @author EDG
#' @keywords internal
#' @noRd
ranger_split_criterion <- function(model) {
  if (model[["treetype"]] == "Survival") {
    return(switch(
      model[["splitrule"]],
      logrank = "log-rank statistic",
      extratrees = "log-rank statistic, at randomly drawn split points",
      C = "concordance index",
      maxstat = "maximally selected rank statistic",
      model[["splitrule"]]
    ))
  }
  regression <- model[["treetype"]] == "Regression"
  switch(
    model[["splitrule"]] %||% if (regression) "variance" else "gini",
    gini = "Gini index",
    hellinger = "Hellinger distance",
    variance = "variance of the outcome",
    extratrees = if (regression) {
      "variance of the outcome, at randomly drawn split points"
    } else {
      "Gini index, at randomly drawn split points"
    },
    maxstat = "maximally selected rank statistic",
    beta = "beta log-likelihood",
    poisson = "Poisson deviance",
    model[["splitrule"]]
  )
} # /rtemis::ranger_split_criterion


# %% varimp_super.class_ranger ----
#' Get variable importance from Ranger model
#'
#' @param model `ranger` model object.
#'
#' @keywords internal
#' @noRd
method(varimp_super, class_ranger) <- function(model) {
  check_inherits(model, "ranger")
  mode <- model[["importance.mode"]]
  if (is.null(mode) || mode == "none") {
    return(NULL)
  }
  vi <- ranger::importance(model)
  criterion <- ranger_split_criterion(model)
  regularized <- if (isTRUE(model[["rtemis_gain_regularized"]])) {
    paste0(
      ", with the gain of splits on predictors new to the forest multiplied ",
      "by the regularization factor"
    )
  } else {
    ""
  }
  held_out <- isTRUE(model[["rtemis_holdout"]])
  measure <- switch(
    mode,
    impurity = importance_measure(
      names(vi),
      unname(vi),
      kind = "split_gain",
      description = paste0(
        "Decrease in the split criterion (",
        criterion,
        ") from splits on the predictor, summed over the splits of each tree ",
        "on its sample of training cases and averaged over trees",
        regularized,
        " (ranger)."
      )
    ),
    impurity_corrected = importance_measure(
      names(vi),
      unname(vi),
      kind = "corrected_split_gain",
      signed = TRUE,
      description = paste0(
        "Actual impurity reduction: the decrease in the split criterion (",
        criterion,
        ") from splits on the predictor, corrected by permuted copies of the ",
        "predictors for the bias of impurity measures toward predictors with ",
        "many split points; a small or negative value is a small estimated ",
        "importance (ranger)."
      )
    ),
    permutation = importance_measure(
      names(vi),
      unname(vi),
      kind = "permutation",
      computed_on = if (held_out) "held_out" else "out_of_bag",
      signed = TRUE,
      description = paste0(
        "Increase in prediction error on ",
        if (held_out) {
          "the held-out cases (case weight 0)"
        } else {
          "each tree's out-of-bag cases"
        },
        " when the predictor's values are permuted, averaged over trees",
        if (isTRUE(model[["rtemis_importance_scaled"]])) {
          " and divided by its standard error"
        },
        " (ranger)."
      )
    )
  )
  VariableImportance(measures = list(importance = measure))
} # /rtemis::varimp_super.class_ranger

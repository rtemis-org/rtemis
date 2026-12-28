# train_TabNet.R
# ::rtemis::
# 2025- EDG rtemis.org

# %% train_.TabNetHyperparameters ----
#' Train a TabNet model
#'
#' Train a TabNet model using `TabNet`.
#'
#' TabNet does not work in the presence of missing values and takes no case weights.
#'
#' @param hyperparameters `TabNetHyperparameters` object: make using [setup_TabNet].
#' @param x tabular data: Training set.
#' @param weights NULL: tabnet takes no case weights, and any other value is refused.
#' @param dat_validation Optional tabular data: Not used -- tabnet stops early on
#'   the `valid_split` part of the training set.
#' @param weights_validation Optional Numeric vector: Not used.
#' @param verbosity Integer: Verbosity level.
#'
#' @return Object of class `TabNet`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(train_, TabNetHyperparameters) <- function(
  hyperparameters,
  x,
  weights = NULL,
  dat_validation = NULL,
  weights_validation = NULL,
  execution_config = setup_FutureExecution(),
  verbosity = 1L
) {
  # Checks ----
  # `tabnet_fit()` accepts `weights` and does not use them.
  if (!is.null(weights)) {
    rtemis.core::abort(
      "Case weights are not supported by tabnet. Set `ifw = FALSE` in the hyperparameters and do not pass `weights`.",
      class = "rtemis_unsupported_error"
    )
  }

  # Dependencies ----
  check_dependencies("torch", "tabnet")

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

  # Scale data ----
  y <- outcome(x)
  prp <- preprocess(
    features(x),
    config = setup_Preprocessor(scale = TRUE, center = TRUE),
    verbosity = verbosity - 1L
  )
  x <- prp@preprocessed
  check_standardized(x, hyperparameters@algorithm)

  # Train ----
  # TabNet expects standardized (centered and scaled) numeric predictors, and
  # encodes categorical predictors internally.
  config <- get_tabnet_config(hyperparameters)
  config[["verbose"]] <- verbosity > 0L
  # Resolved here; tabnet's own "auto" picks mps on Apple silicon: see
  # `training_device()`. Prediction runs on the same device, since
  # the fitted network lives there.
  config[["device"]] <- torch_device_name(
    training_device(hyperparameters, execution_config@device),
    execution_config@device
  )
  set_torch_threads(prop(hyperparameters, "n_workers"), verbosity = verbosity)
  model <- tabnet::tabnet_fit(
    x = x,
    y = y,
    config = config
  )
  check_inherits(model, "tabnet_fit")
  # tabnet resolves unset widths into the fitted network's configuration.
  # `importance_sample_size` stays unset where unset: its count follows the
  # number of training cases.
  get_fitted_config <- model[["fit"]][["config"]]
  hyperparameters <- record_backend_values(
    hyperparameters,
    list(
      decision_width = as.integer(get_fitted_config[["n_d"]]),
      attention_width = as.integer(get_fitted_config[["n_a"]])
    )
  )
  list(model = model, preprocessor = prp, hyperparameters = hyperparameters)
} # /rtemis::train_.TabNetHyperparameters


# %% training_device.TabNetHyperparameters ----
#' The device TabNet will train on
#'
#' Resolved by rtemis, as for MLP. tabnet's own `"auto"` prefers mps on Apple
#' silicon, which is slower than the CPU for TabNet at every size rtemis
#' benchmarked; mps runs only when requested.
#'
#' @param x `TabNetHyperparameters` object.
#' @param requested Optional `DeviceConfig` object.
#'
#' @return Character or NULL, when libtorch is not installed.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(training_device, TabNetHyperparameters) <- function(
  x,
  requested = NULL
) {
  torch_training_device(requested)
} # /rtemis::training_device.TabNetHyperparameters


# %% predict_super.class_tabnet_fit ----
#' Predict from TabNet model
#'
#' @param model TabNet model.
#' @param newdata data.frame or similar: Data to predict on.
#' @param type Character: "Regression" or "Classification".
#'
#' @keywords internal
#' @noRd
method(predict_super, class_tabnet_fit) <- function(
  model,
  newdata,
  type = NULL,
  execution_config = NULL,
  verbosity = 0L
) {
  check_dependencies("torch", "tabnet")
  set_torch_threads(algorithm_threads(execution_config), verbosity = verbosity)
  if (type == "Regression") {
    predict(model, new_data = newdata)[[1]]
  } else if (type == "Classification") {
    predicted <- predict(model, new_data = newdata, type = "prob")
    # hardhat prefixes probability column names; the result contract uses labels.
    names(predicted) <- sub("^\\.pred_", "", names(predicted))
    if (NCOL(predicted) == 2) {
      predicted[[2]]
    } else {
      predicted
    }
  }
} # /rtemis::predict_super.class_tabnet_fit


# %% varimp_super.class_tabnet_fit ----
#' Get variable importance from TabNet model
#'
#' @param model TabNet model.
#'
#' @keywords internal
#' @noRd
method(varimp_super, class_tabnet_fit) <- function(model) {
  NULL
} # /rtemis::varimp_super.class_tabnet_fit

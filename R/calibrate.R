# calibrate.R
# ::rtemis::
# 2025- EDG rtemis.org

# %% check_calibration_hyperparameters ----
#' Check the requested calibrator
#'
#' Any `Hyperparameters` object is accepted, but only a monotonic algorithm
#' keeps the ranking of the cases -- see `calibration_algorithms`.
#'
#' Inverse frequency weighting is refused: it fits the calibrator to other class
#' frequencies than those of the calibration cases, which are what a calibrated
#' probability states.
#'
#' @param hyperparameters Optional `Hyperparameters` object. NULL requests the
#' default calibrator, which `default_calibrator()` chooses.
#'
#' @return `hyperparameters`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_calibration_hyperparameters <- function(hyperparameters) {
  if (is.null(hyperparameters)) {
    return(invisible(NULL))
  }
  if (is.data.frame(hyperparameters)) {
    rtemis.core::abort(
      "`hyperparameters` must be a `Hyperparameters` object, not a data set.\n",
      "Pass the calibration cases by name: `calibrate(x, calibration = dat)`.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  check_is_S7(hyperparameters, Hyperparameters)
  if (isTRUE(hyperparameters[["ifw"]])) {
    rtemis.core::abort(
      "`ifw` must be FALSE for a calibrator. IFW changes the class frequencies ",
      "that the calibrated probabilities are to match.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  invisible(hyperparameters)
} # /rtemis::check_calibration_hyperparameters


# %% ISOTONIC_MIN_CASES ----
# Number of calibration cases from which isotonic regression is the default
# calibrator of a classification. With fewer, the two parameters of logistic
# calibration give a lower Brier score and log loss than the many steps of
# isotonic regression (`data-raw/benchmark_calibrators.R`).
ISOTONIC_MIN_CASES <- 1000L


# %% default_calibrator ----
#' Default calibrator of a task
#'
#' @param type Character \{"Classification", "Survival"\}: Task of the model to
#' calibrate.
#' @param n_cases Integer: Number of calibration cases. For a resampled model,
#' the number of its smallest test set, so that all its models are calibrated by
#' one algorithm.
#'
#' @return `Hyperparameters` object.
#'
#' @author EDG
#' @keywords internal
#' @noRd
default_calibrator <- function(type, n_cases) {
  # For a survival model, no distribution of AFT gives a lower integrated Brier
  # score than its default "weibull" by 0.001 or more, with 100 to 1,000 cases
  # (`data-raw/benchmark_survival_calibrators.R`).
  get_default_hyperparameters(
    if (type == "Survival") {
      "AFT"
    } else if (n_cases < ISOTONIC_MIN_CASES) {
      "LogisticCalibration"
    } else {
      "Isotonic"
    }
  )
} # /rtemis::default_calibrator


# %% calibration_execution ----
#' Resolve the execution config calibration models are trained under
#'
#' @param execution_config Optional `ExecutionConfig` object.
#'
#' @return `ExecutionConfig` object: `execution_config`, or a serial config
#'   when NULL.
#'
#' @author EDG
#' @keywords internal
#' @noRd
calibration_execution <- function(execution_config) {
  if (is.null(execution_config)) {
    return(setup_SerialExecution())
  }
  check_is_S7(execution_config, ExecutionConfig)
  execution_config
} # /rtemis::calibration_execution


# %% check_calibration_model ----
#' Refuse a model that cannot be calibrated
#'
#' @param x `Supervised` or `SupervisedRes` object.
#' @param ... Arguments no method of `calibrate()` takes.
#'
#' @return `x`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_calibration_model <- function(x, ...) {
  if (...length() > 0L) {
    given <- ...names() %||% rep("", ...length())
    rtemis.core::abort(
      "Every argument of `calibrate()` must be one that it takes for a ",
      S7_class(x)@name,
      " model; received ",
      toString(ifelse(
        nzchar(given),
        paste0("`", given, "`"),
        "an argument without a name"
      )),
      ".",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  if (prop_exists(x, "calibrator")) {
    rtemis.core::abort(
      "`x` must be an uncalibrated model, not a `",
      S7_class(x)@name,
      "`.\nCalibrate the model that `train()` returned.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  if (identical(x@type, "Classification")) {
    y <- if (S7_inherits(x, SupervisedRes)) {
      x@models[[1L]]@y_training
    } else {
      x@y_training
    }
    if (nlevels(y) != 2L) {
      rtemis.core::abort(
        "`calibrate()` supports binary classification; the outcome of `x` has ",
        nlevels(y),
        " classes.",
        class = c("rtemis_unsupported_error", "rtemis_input_error")
      )
    }
  }
  invisible(x)
} # /rtemis::check_calibration_model


# %% check_calibration_outcome ----
#' Require an outcome a calibrator can be fitted on
#'
#' @param x `Classification` or `Survival` object: Model to calibrate.
#' @param y Factor or `survival_outcome` vector: Outcomes of the calibration
#' cases.
#' @param what Character: Name of the outcome in messages, in backticks.
#'
#' @return NULL, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_calibration_outcome <- function(x, y, what) {
  survival <- S7_inherits(x, Survival)
  if (survival) {
    check_is_survival_outcome(y, gsub("`", "", what, fixed = TRUE))
    check_same_time_unit(y, x@y_training, what, "the training set of `x`")
  } else {
    check_inherits(y, "factor")
    classes <- levels(x@y_training)
    if (!identical(levels(y), classes)) {
      rtemis.core::abort(
        what,
        " must have the levels of the training outcome in the same order, ",
        toString(paste0("\"", classes, "\"")),
        "; received ",
        toString(paste0("\"", levels(y), "\"")),
        ".\nThe second level is the positive class.",
        class = c("rtemis_value_error", "rtemis_input_error")
      )
    }
  }
  missing_cases <- sum(is.na(y))
  if (missing_cases > 0L) {
    rtemis.core::abort(
      what,
      " must have no missing values; ",
      missing_cases,
      " of ",
      length(y),
      " cases have one.",
      class = c("rtemis_missing_data", "rtemis_data_error")
    )
  }
  if (survival) {
    if (!any(survival_event(y) == 1)) {
      rtemis.core::abort(
        what,
        " must include at least one event; all ",
        length(y),
        " cases are censored.",
        class = c("rtemis_value_error", "rtemis_data_error")
      )
    }
  } else if (length(unique(y)) < 2L) {
    rtemis.core::abort(
      what,
      " must include cases of both classes; all ",
      length(y),
      " are \"",
      as.character(y[1L]),
      "\".",
      class = c("rtemis_value_error", "rtemis_data_error")
    )
  }
  invisible(NULL)
} # /rtemis::check_calibration_outcome


# %% calibration_scores ----
#' The stored scores a calibrator maps
#'
#' @param x `Classification` or `Survival` object.
#' @param sample Character: "training", "validation", or "test".
#'
#' @return Numeric vector: Probabilities of the positive class or risk scores,
#' one per case; NULL where the sample is not stored.
#'
#' @author EDG
#' @keywords internal
#' @noRd
calibration_scores <- function(x, sample) {
  if (S7_inherits(x, Survival)) {
    predicted <- prop(x, paste0("predicted_", sample))
    if (!is.null(predicted)) calibration_risk(predicted)
  } else {
    positive_prob(prop(x, paste0("predicted_prob_", sample)))
  }
} # /rtemis::calibration_scores


# %% calibration_risk ----
#' Risk scores on the scale a survival calibrator is fitted on
#'
#' A calibrator such as an accelerated failure time model is linear in the
#' score on the scale of log time. A score that is a rate therefore enters as
#' its logarithm.
#'
#' @param predicted `SurvivalPrediction` object of the model to calibrate.
#'
#' @return Numeric vector, one value per case, in the order of the risk scores.
#'
#' @author EDG
#' @keywords internal
#' @noRd
calibration_risk <- function(predicted) {
  if (isTRUE(SURVIVAL_PARTS[[predicted@algorithm]][["rate_scale"]])) {
    log(predicted@risk_score)
  } else {
    predicted@risk_score
  }
} # /rtemis::calibration_risk


# %% is_stored_sample ----
#' Whether calibration cases are a sample stored on the model
#'
#' Compared on the outcomes and the scores in order, so it holds for a data set
#' and for a pair of vectors. The same cases in another order, and a part of
#' them, are not recognized.
#'
#' @param x `Classification` or `Survival` object.
#' @param sample Character: "training" or "test".
#' @param scores Numeric vector: Scores of the calibration cases.
#' @param y Factor or survival outcome: Outcomes of the calibration cases.
#'
#' @return Logical.
#'
#' @author EDG
#' @keywords internal
#' @noRd
is_stored_sample <- function(x, sample, scores, y) {
  stored <- calibration_scores(x, sample)
  !is.null(stored) &&
    same_outcomes(y, prop(x, paste0("y_", sample))) &&
    isTRUE(all.equal(
      as.numeric(scores),
      as.numeric(stored),
      check.attributes = FALSE
    ))
} # /rtemis::is_stored_sample


# %% same_outcomes ----
#' Whether two outcomes are equal case by case
#'
#' @param x,y Factor or survival outcome.
#'
#' @return Logical.
#'
#' @author EDG
#' @keywords internal
#' @noRd
same_outcomes <- function(x, y) {
  values <- function(v) {
    if (is.factor(v)) {
      as.character(v)
    } else {
      list(survival_time(v), as.logical(survival_event(v)))
    }
  }
  !is.null(x) && !is.null(y) && identical(values(x), values(y))
} # /rtemis::same_outcomes


# %% calibration_frame ----
#' The table a calibrator is trained on
#'
#' For a survival model the outcome carries the times of the model's own
#' predictions, so that the calibrated curves are read at the same times.
#'
#' @param x `Classification` or `Survival` object: Model to calibrate.
#' @param scores Numeric vector: Scores of the cases.
#' @param y Factor or survival outcome: Outcomes of the cases.
#'
#' @return data.table with one score column and the outcome.
#'
#' @author EDG
#' @keywords internal
#' @noRd
calibration_frame <- function(x, scores, y) {
  if (S7_inherits(x, Survival)) {
    y <- new_survival_outcome(
      survival_time(y),
      survival_event(y),
      survival_time_unit(y)
    )
    attr(y, "times") <- x@predicted_training@times
    data.table(risk_score = scores, survival = y)
  } else {
    data.table(predicted_probabilities = scores, true_labels = y)
  }
} # /rtemis::calibration_frame


# %% calibrate_model ----
#' Fit the calibrator of a single model
#'
#' The one path of `calibrate()` for a `Classification` and a `Survival` model.
#' The calibration cases come as a data set, which the model predicts here, or
#' as scores with their outcomes.
#'
#' A calibrator fitted on the model's own test set leaves that set without
#' calibrated results: its cases cannot also assess the calibrator.
#'
#' @param x `Classification` or `Survival` object.
#' @param calibration Optional tabular data: Calibration cases.
#' @param scores Optional Numeric vector: Scores of the calibration cases,
#' where `calibration` is NULL.
#' @param y Optional Factor: Outcomes that go with `scores`.
#' @param y_name Character: Name of `y` in messages, in backticks.
#' @param hyperparameters Optional `Hyperparameters` object. NULL uses
#' `default_calibrator()`.
#' @param execution_config Optional `ExecutionConfig` object.
#' @param verbosity Integer: Verbosity level.
#'
#' @return `CalibratedClassification` or `CalibratedSurvival` object.
#'
#' @author EDG
#' @keywords internal
#' @noRd
calibrate_model <- function(
  x,
  calibration = NULL,
  scores = NULL,
  y = NULL,
  y_name = "`true_labels`",
  hyperparameters = NULL,
  execution_config = NULL,
  verbosity = 1L
) {
  execution_config <- calibration_execution(execution_config)
  verbosity <- clean_int(verbosity)
  fingerprint <- NULL
  if (!is.null(calibration)) {
    check_inherits(calibration, "data.frame")
    y <- outcome(calibration)
    y_name <- "`outcome(calibration)`"
    check_calibration_outcome(x, y, y_name)
    predicted <- predict_each_case(
      x,
      as.data.frame(features(calibration)),
      "`calibration`"
    )
    scores <- if (S7_inherits(x, Survival)) {
      calibration_risk(predicted)
    } else {
      positive_prob(predicted)
    }
    fingerprint <- data_fingerprint(calibration)
  } else {
    check_calibration_outcome(x, y, y_name)
  }
  if (is_stored_sample(x, "training", scores, y)) {
    rtemis.core::abort(
      "The calibration cases must be cases that `x` was not trained on; these ",
      "are its training set.\nA model fits its training cases more closely ",
      "than new ones, and a calibrator fitted on them corrects too little.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  hyperparameters <- hyperparameters %||%
    default_calibrator(x@type, n_cases = length(y))
  on_test <- is_stored_sample(x, "test", scores, y)
  dat_test <- if (!on_test && !is.null(x@y_test)) {
    calibration_frame(x, calibration_scores(x, "test"), x@y_test)
  }
  if (verbosity > 0L) {
    msg(
      fmt("<>", col = col_calibrator, bold = TRUE),
      "Calibrating",
      x@algorithm,
      paste0(tolower(x@type), "...")
    )
    if (on_test) {
      msg(
        "The calibration cases are the test set of `x`. They cannot assess",
        "the calibrator, so the result has no calibrated test metrics."
      )
    }
  }
  cal_model <- train(
    calibration_frame(x, scores, y),
    dat_test = dat_test,
    hyperparameters = hyperparameters,
    execution_config = execution_config,
    verbosity = verbosity
  )
  calibrated <- if (S7_inherits(x, Survival)) {
    CalibratedSurvival
  } else {
    CalibratedClassification
  }
  calibration_outro(
    calibrated(
      x,
      cal_model,
      calibration_fingerprint = fingerprint,
      calibrated_on_test = on_test
    ),
    verbosity
  )
} # /rtemis::calibrate_model


# %% calibrate_resampled ----
#' Fit the calibrators of a resampled model
#'
#' Each model is calibrated on its own test predictions, by a resampled
#' calibrator, so that each case is calibrated by fits that did not use it.
#'
#' @param x `ClassificationRes` or `SurvivalRes` object.
#' @param calibration Must be NULL.
#' @param hyperparameters Optional `Hyperparameters` object. NULL uses
#' `default_calibrator()`.
#' @param resampler_config `ResamplerConfig` object.
#' @param execution_config Optional `ExecutionConfig` object.
#' @param train_verbosity Integer: Verbosity level of the calibrators' training.
#' @param verbosity Integer: Verbosity level.
#'
#' @return `CalibratedClassificationRes` or `CalibratedSurvivalRes` object.
#'
#' @author EDG
#' @keywords internal
#' @noRd
calibrate_resampled <- function(
  x,
  calibration = NULL,
  hyperparameters = NULL,
  resampler_config,
  execution_config = NULL,
  train_verbosity = 0L,
  verbosity = 1L
) {
  if (!is.null(calibration)) {
    rtemis.core::abort(
      "`calibration` must be NULL for a resampled model. Each of its models is ",
      "calibrated on its own test predictions.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  execution_config <- calibration_execution(execution_config)
  check_is_S7(resampler_config, ResamplerConfig)
  hyperparameters <- hyperparameters %||%
    default_calibrator(
      x@type,
      n_cases = min(vapply(x@models, function(mod) length(mod@y_test), 1L))
    )
  verbosity <- clean_int(verbosity)
  if (verbosity > 0L) {
    msg(
      fmt("<>", col = col_calibrator, bold = TRUE),
      "Calibrating",
      x@algorithm,
      "resampled",
      paste0(tolower(x@type), "...")
    )
  }
  calmods <- lapply(x@models, function(mod) {
    train(
      calibration_frame(mod, calibration_scores(mod, "test"), mod@y_test),
      hyperparameters = hyperparameters,
      outer_resampling_config = resampler_config,
      execution_config = execution_config,
      verbosity = train_verbosity
    )
  })
  names(calmods) <- names(x@models)
  calibrated <- if (S7_inherits(x, SurvivalRes)) {
    CalibratedSurvivalRes
  } else {
    CalibratedClassificationRes
  }
  calibration_outro(calibrated(x, calmods), verbosity)
} # /rtemis::calibrate_resampled


# %% calibration_outro ----
# Print a calibrated model at the end of `calibrate()` and return it.
calibration_outro <- function(x, verbosity) {
  if (verbosity > 0L) {
    message()
    print(x)
    message()
    msg(fmt("</>", col = col_calibrator, bold = TRUE), "Calibration done.")
  }
  x
} # /rtemis::calibration_outro


# %% calibrate.Classification ----
# The calibration cases are `calibration`, or the pair `predicted_probabilities`
# and `true_labels`, whose order and origin cannot be checked.
method(calibrate, Classification) <- function(
  x,
  hyperparameters = NULL,
  execution_config = NULL,
  verbosity = 1L,
  calibration = NULL,
  ...,
  predicted_probabilities = NULL,
  true_labels = NULL
) {
  check_calibration_model(x, ...)
  check_calibration_hyperparameters(hyperparameters)
  pair <- !is.null(predicted_probabilities) || !is.null(true_labels)
  if (is.null(calibration) != pair) {
    rtemis.core::abort(
      "The calibration cases must be given once: `calibration`, a data set ",
      "with the predictors and the outcome, or both `predicted_probabilities` ",
      "and `true_labels`; received ",
      if (pair) "both forms" else "neither",
      ".",
      class = c("rtemis_null_input", "rtemis_input_error")
    )
  }
  if (pair) {
    predicted_probabilities <- check_calibration_pair(
      predicted_probabilities,
      true_labels
    )
  }
  calibrate_model(
    x,
    calibration = calibration,
    scores = predicted_probabilities,
    y = true_labels,
    hyperparameters = hyperparameters,
    execution_config = execution_config,
    verbosity = verbosity
  )
} # /rtemis::calibrate.Classification


# %% check_calibration_pair ----
#' Check probabilities supplied with their labels
#'
#' @param predicted_probabilities Numeric vector or one-column matrix.
#' @param true_labels Factor.
#'
#' @return Numeric vector: Probability of the positive class of each case.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_calibration_pair <- function(predicted_probabilities, true_labels) {
  if (is.null(predicted_probabilities) || is.null(true_labels)) {
    rtemis.core::abort(
      "`predicted_probabilities` and `true_labels` must be given together.",
      class = c("rtemis_null_input", "rtemis_input_error")
    )
  }
  if (NCOL(predicted_probabilities) != 1L) {
    rtemis.core::abort(
      "`predicted_probabilities` must be a vector or a one-column matrix with ",
      "the probability of the positive class, not a matrix of ",
      NCOL(predicted_probabilities),
      " columns.",
      class = c("rtemis_dim_error", "rtemis_input_error")
    )
  }
  scores <- positive_prob(predicted_probabilities)
  check_float01inc(scores, arg_name = "predicted_probabilities")
  if (length(scores) != length(true_labels)) {
    rtemis.core::abort(
      "`predicted_probabilities` and `true_labels` must have one value for ",
      "each case; received ",
      length(scores),
      " and ",
      length(true_labels),
      ".",
      class = c("rtemis_length_error", "rtemis_input_error")
    )
  }
  scores
} # /rtemis::check_calibration_pair


# %% calibrate.Survival ----
method(calibrate, Survival) <- function(
  x,
  hyperparameters = NULL,
  execution_config = NULL,
  verbosity = 1L,
  calibration = NULL,
  ...
) {
  check_calibration_model(x, ...)
  check_calibration_hyperparameters(hyperparameters)
  if (is.null(calibration)) {
    rtemis.core::abort(
      "`calibration` must be a data set with the predictors and the survival ",
      "outcome of cases that `x` was not trained on; none was given.",
      class = c("rtemis_null_input", "rtemis_input_error")
    )
  }
  calibrate_model(
    x,
    calibration = calibration,
    hyperparameters = hyperparameters,
    execution_config = execution_config,
    verbosity = verbosity
  )
} # /rtemis::calibrate.Survival


# %% calibrate.ClassificationRes ----
method(calibrate, ClassificationRes) <- function(
  x,
  hyperparameters = NULL,
  execution_config = NULL,
  verbosity = 1L,
  calibration = NULL,
  ...,
  resampler_config = setup_KFold(n_resamples = 5L),
  train_verbosity = 0L
) {
  check_calibration_model(x, ...)
  check_calibration_hyperparameters(hyperparameters)
  calibrate_resampled(
    x,
    calibration = calibration,
    hyperparameters = hyperparameters,
    resampler_config = resampler_config,
    execution_config = execution_config,
    train_verbosity = train_verbosity,
    verbosity = verbosity
  )
} # /rtemis::calibrate.ClassificationRes


# %% calibrate.SurvivalRes ----
method(calibrate, SurvivalRes) <- function(
  x,
  hyperparameters = NULL,
  execution_config = NULL,
  verbosity = 1L,
  calibration = NULL,
  ...,
  resampler_config = setup_KFold(n_resamples = 5L),
  train_verbosity = 0L
) {
  check_calibration_model(x, ...)
  check_calibration_hyperparameters(hyperparameters)
  calibrate_resampled(
    x,
    calibration = calibration,
    hyperparameters = hyperparameters,
    resampler_config = resampler_config,
    execution_config = execution_config,
    train_verbosity = train_verbosity,
    verbosity = verbosity
  )
} # /rtemis::calibrate.SurvivalRes


# %% calibrate.Supervised ----
# A model without class probabilities or a risk score.
method(calibrate, Supervised) <- function(
  x,
  hyperparameters = NULL,
  execution_config = NULL,
  verbosity = 1L,
  calibration = NULL,
  ...
) {
  check_task_supported(
    x@type,
    "calibrate",
    supported = c("Classification", "Survival")
  )
} # /rtemis::calibrate.Supervised


# %% calibrate.SupervisedRes ----
method(calibrate, SupervisedRes) <- function(
  x,
  hyperparameters = NULL,
  execution_config = NULL,
  verbosity = 1L,
  calibration = NULL,
  ...
) {
  check_task_supported(
    x@type,
    "calibrate",
    supported = c("Classification", "Survival")
  )
} # /rtemis::calibrate.SupervisedRes

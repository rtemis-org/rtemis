# survival_curves.R
# ::rtemis::
# 2026- EDG rtemis.org

# Step functions of time shared by the survival learners and metrics. A curve
# is a vector of increasing times with the value from each time on; before the
# first time a survival is 1 and a cumulative hazard is 0.

# Most times a stored survival curve holds. With 100 quantiles of the event
# times, a curve read at the grid differs from the full one by about 0.01.
SURVIVAL_GRID_SIZE <- 100L

# Share of cases that must still be at risk at the last time of the grid. Later
# than that, both the curves and the censoring weights rest on few cases.
SURVIVAL_GRID_AT_RISK <- 0.1


# %% survival_grid ----
#' Times at which a run reports survival
#'
#' Quantiles of the training event times, up to the last event time with at
#' least `SURVIVAL_GRID_AT_RISK` of the cases at risk. A run computes the grid
#' once, from its whole training set, so the integrated Brier scores of all
#' folds and grid cells cover the same period.
#'
#' @param y `survival_outcome` vector.
#'
#' @return Numeric vector: Increasing event times, at most
#'   `SURVIVAL_GRID_SIZE`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
survival_grid <- function(y) {
  time <- survival_time(y)
  events <- sort(time[survival_event(y) == 1])
  # Share of cases with a time at or after each event time.
  at_risk <- 1 -
    findInterval(events, sort(time), left.open = TRUE) / length(time)
  within <- events[at_risk >= SURVIVAL_GRID_AT_RISK]
  if (length(within) == 0L) {
    within <- events
  }
  # Type 1 returns observed event times.
  unique(stats::quantile(
    within,
    probs = seq(0, 1, length.out = SURVIVAL_GRID_SIZE),
    type = 1L,
    names = FALSE
  ))
} # /rtemis::survival_grid


# %% with_survival_grid ----
#' Attach the run's time grid to the outcome column
#'
#' The grid travels as an attribute of the column, which row subsetting keeps,
#' so every fold and grid cell reads the grid of the run it belongs to,
#' in-process and in a worker alike.
#'
#' @param x Tabular data: Survival outcome in the last column.
#'
#' @return `x`, unchanged where its outcome already has a grid.
#'
#' @author EDG
#' @keywords internal
#' @noRd
with_survival_grid <- function(x) {
  y <- outcome(x)
  if (!is.null(attr(y, "times", exact = TRUE))) {
    return(x)
  }
  attr(y, "times") <- survival_grid(y)
  if (is.data.table(x)) {
    # A shallow copy: `set()` replaces the column in the copy alone.
    x <- x[, names(x), with = FALSE]
    set(x, j = NCOL(x), value = y)
  } else {
    x[[NCOL(x)]] <- y
  }
  x
} # /rtemis::with_survival_grid


# %% outcome_survival_grid ----
#' Time grid of a survival outcome
#'
#' @param y `survival_outcome` vector.
#'
#' @return Numeric vector: The attached grid, or one computed from `y`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
outcome_survival_grid <- function(y) {
  attr(y, "times", exact = TRUE) %||% survival_grid(y)
} # /rtemis::outcome_survival_grid


# %% step_columns ----
#' Read step curves at given times
#'
#' @param curves Numeric matrix: One row per case, one column per element of
#'   `curve_times`.
#' @param curve_times Numeric: Increasing times at which the curves step.
#' @param times Numeric: Times to read.
#' @param before Numeric: Value before the first step.
#'
#' @return Numeric matrix, one column per element of `times`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
step_columns <- function(curves, curve_times, times, before = 1) {
  index <- findInterval(times, curve_times)
  out <- matrix(before, nrow = nrow(curves), ncol = length(times))
  known <- index > 0L
  out[, known] <- curves[, index[known], drop = FALSE]
  out
} # /rtemis::step_columns


# %% curve_median ----
#' Median time of step survival curves
#'
#' @param survival Numeric matrix: One row per case, one column per time.
#' @param times Numeric: Increasing times.
#'
#' @return Numeric vector: First time with survival at most 0.5; `NA` where a
#'   curve stays above it.
#'
#' @author EDG
#' @keywords internal
#' @noRd
curve_median <- function(survival, times) {
  # Survival never increases, so the columns above 0.5 come first.
  times[rowSums(survival > 0.5) + 1L]
} # /rtemis::curve_median


# %% baseline_hazard ----
#' Efron estimate of the baseline cumulative hazard
#'
#' The estimate that matches a Cox partial likelihood with the Efron treatment
#' of ties.
#'
#' @param y `survival_outcome` vector: Training outcome.
#' @param lp Numeric: Log hazard ratio of each training case.
#' @param weights Optional Numeric: Case weights.
#'
#' @return Named list: `time`, the distinct event times; `cumulative_hazard` at
#'   each, for a case whose `lp` equals `center`; and `center`, the mean of
#'   `lp`, which keeps the exponentials in range.
#'
#' @author EDG
#' @keywords internal
#' @noRd
baseline_hazard <- function(y, lp, weights = NULL) {
  time <- survival_time(y)
  event <- survival_event(y) == 1
  weights <- weights %||% rep(1, length(time))
  center <- mean(lp)
  risk <- weights * exp(lp - center)

  event_times <- sort(unique(time[event]))
  # Total risk of the cases with a time at or after each event time.
  ordering <- order(time)
  before <- findInterval(event_times, time[ordering], left.open = TRUE)
  at_risk <- sum(risk) - c(0, cumsum(risk[ordering]))[before + 1L]

  tied <- match(time[event], event_times)
  n_tied <- tabulate(tied, nbins = length(event_times))
  sum_by_time <- function(x) {
    as.numeric(tapply(x, factor(tied, seq_along(event_times)), sum))
  }
  weight_tied <- sum_by_time(weights[event])
  risk_tied <- sum_by_time(risk[event])
  increments <- vapply(
    seq_along(event_times),
    function(k) {
      removed <- (seq_len(n_tied[[k]]) - 1) / n_tied[[k]] * risk_tied[[k]]
      sum(weight_tied[[k]] / n_tied[[k]] / (at_risk[[k]] - removed))
    },
    numeric(1L)
  )
  list(
    time = event_times,
    cumulative_hazard = cumsum(increments),
    center = center
  )
} # /rtemis::baseline_hazard


# %% proportional_hazards_prediction ----
#' Survival prediction of a proportional hazards model
#'
#' @param algorithm Character: Algorithm name.
#' @param lp Numeric: Log hazard ratio per case.
#' @param risk_score Numeric: Risk score to report per case.
#' @param baseline Named list: `baseline_hazard()` output.
#' @param times Numeric: Times of the survival columns.
#'
#' @return `SurvivalPrediction` object, without a time unit.
#'
#' @author EDG
#' @keywords internal
#' @noRd
proportional_hazards_prediction <- function(
  algorithm,
  lp,
  baseline,
  times,
  risk_score = lp
) {
  lp <- as.numeric(lp)
  hazard <- baseline[["cumulative_hazard"]]
  ratio <- exp(lp - baseline[["center"]])
  at_times <- c(0, hazard)[findInterval(times, baseline[["time"]]) + 1L]
  # S(t) <= 0.5 where the baseline hazard reaches log(2) / ratio.
  crossing <- findInterval(log(2) / ratio, hazard, left.open = TRUE) + 1L
  SurvivalPrediction(
    algorithm = algorithm,
    risk_score = as.numeric(risk_score),
    median_time = baseline[["time"]][crossing],
    survival = exp(-outer(ratio, at_times)),
    times = times
  )
} # /rtemis::proportional_hazards_prediction


# %% AFT_ERRORS ----
# Error distributions of an accelerated failure time model,
# `log(time) = location + scale * z`. `survival` is the probability that the
# error exceeds z; `median` is the z at which it is 0.5. "extreme" is the
# smallest extreme value distribution, which makes time Weibull.
AFT_ERRORS <- list(
  extreme = list(
    survival = function(z) exp(-exp(z)),
    median = log(log(2))
  ),
  normal = list(
    survival = function(z) stats::pnorm(z, lower.tail = FALSE),
    median = 0
  ),
  logistic = list(
    survival = function(z) stats::plogis(z, lower.tail = FALSE),
    median = 0
  )
)


# %% accelerated_failure_prediction ----
#' Survival prediction of an accelerated failure time model
#'
#' @param algorithm Character: Algorithm name.
#' @param location Numeric: Location of log time per case.
#' @param scale Numeric (0, Inf): Scale of the error.
#' @param error Character \{"extreme", "normal", "logistic"\}: Distribution of
#' the error.
#' @param times Numeric: Times of the survival columns.
#'
#' @return `SurvivalPrediction` object, without a time unit.
#'
#' @author EDG
#' @keywords internal
#' @noRd
accelerated_failure_prediction <- function(
  algorithm,
  location,
  scale,
  error,
  times
) {
  location <- as.numeric(location)
  form <- AFT_ERRORS[[error]]
  survival <- form[["survival"]](outer(-location, log(times), "+") / scale)
  SurvivalPrediction(
    algorithm = algorithm,
    risk_score = -location,
    median_time = exp(location + scale * form[["median"]]),
    survival = survival,
    times = times
  )
} # /rtemis::accelerated_failure_prediction


# %% predict_survival ----
#' Predict from a fitted survival model
#'
#' @param model Fitted model object.
#' @param newdata tabular data: Cases to predict, already transformed.
#' @param times Numeric: Increasing times to predict survival at.
#' @param time_unit Optional Character: Unit of the outcome's times.
#' @param execution_config Optional `ExecutionConfig`: As for `predict_super()`.
#' @param verbosity Integer: Verbosity level.
#'
#' @return `SurvivalPrediction` object.
#'
#' @author EDG
#' @keywords internal
#' @noRd
predict_survival <- function(
  model,
  newdata,
  times,
  time_unit = NULL,
  execution_config = NULL,
  verbosity = 0L
) {
  predicted <- survival_super(
    model = model,
    newdata = newdata,
    times = times,
    execution_config = execution_config,
    verbosity = verbosity
  )
  predicted@time_unit <- time_unit
  predicted
} # /rtemis::predict_survival


# %% average_survival_predictions ----
#' Average the predictions of several survival models
#'
#' Survival probabilities share one scale across fits and are averaged. Risk
#' scores do not: each fit has its own reference. The risk score of the result
#' is therefore read from the averaged curve, as the negative mean event-free
#' time up to the last time. The risk score and the median time are read at the
#' times of the run, so they do not depend on the times survival is requested
#' at.
#'
#' @param predictions List of `SurvivalPrediction` objects for the same cases,
#'   one per model, at the times of the run.
#' @param fn Character or function: Aggregator applied per case and time.
#' @param requested Optional list of `SurvivalPrediction` objects for the same
#'   cases and models: Predictions at the times to report survival at. NULL
#'   reports the times of `predictions`.
#'
#' @return `SurvivalPrediction` object.
#'
#' @author EDG
#' @keywords internal
#' @noRd
average_survival_predictions <- function(
  predictions,
  fn = "mean",
  requested = NULL
) {
  reported <- requested %||% predictions
  first <- reported[[1L]]
  if (length(reported) == 1L) {
    return(first)
  }
  average <- function(x) {
    aggregate_fold_predictions(lapply(x, function(p) p@survival), fn)
  }
  survival <- average(predictions)
  times <- predictions[[1L]]@times
  # Area under the step curve: survival is 1 up to the first time.
  widths <- diff(times)
  event_free <- times[[1L]] +
    as.numeric(survival[, seq_along(widths), drop = FALSE] %*% widths)
  SurvivalPrediction(
    algorithm = first@algorithm,
    n_models = length(reported),
    risk_score = -event_free,
    median_time = curve_median(survival, times),
    survival = if (is.null(requested)) survival else average(requested),
    times = first@times,
    time_unit = first@time_unit
  )
} # /rtemis::average_survival_predictions


# %% check_survival_times ----
#' Check the times a survival prediction is requested at
#'
#' @param times Numeric: Requested times.
#' @param object `Survival` object.
#'
#' @return Numeric vector: Increasing distinct times.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_survival_times <- function(times, object) {
  if (!is.numeric(times)) {
    rtemis.core::abort(
      "`times` must be numeric, not ",
      class(times)[[1L]],
      ".",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  if (length(times) == 0L || !all(is.finite(times)) || any(times <= 0)) {
    rtemis.core::abort(
      "`times` must be finite and greater than 0.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  if (is.unsorted(times, strictly = TRUE)) {
    rtemis.core::abort(
      "`times` must be in increasing order without repeats.\n",
      "Use `sort(unique(times))`.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  last <- max(survival_time(object@y_training))
  if (
    !isTRUE(SURVIVAL_PARTS[[object@algorithm]][["extrapolates"]]) &&
      max(times) > last
  ) {
    rtemis.core::abort(
      "`times` must be within the follow-up of the training set, which ends at ",
      format_time(last, survival_time_unit(object@y_training)),
      "; received ",
      format_time(max(times)),
      ".\nThe survival curve of ",
      object@algorithm,
      " is estimated from the training cases and is undefined after the last ",
      "of them.",
      class = c("rtemis_range_error", "rtemis_input_error")
    )
  }
  as.numeric(times)
} # /rtemis::check_survival_times


# %% censoring_survival ----
#' Kaplan-Meier estimate of the censoring distribution
#'
#' Probability of being uncensored. At a time with both events and censorings
#' the events come first, so a case with an event there is not at risk of
#' censoring.
#'
#' @param y `survival_outcome` vector or `SurvivalOutcome` object.
#'
#' @return Function of `(times, before)`: the probability of being uncensored
#'   at `times`, or immediately before them where `before` is TRUE.
#'
#' @author EDG
#' @keywords internal
#' @noRd
censoring_survival <- function(y) {
  time <- survival_time(y)
  censored <- survival_event(y) == 0
  distinct <- sort(unique(time))
  position <- match(time, distinct)
  n_censored <- tabulate(position[censored], nbins = length(distinct))
  n_events <- tabulate(position[!censored], nbins = length(distinct))
  at_risk <- rev(cumsum(rev(n_censored + n_events))) - n_events
  # A time with events only has no risk set for censoring and no step.
  hazard <- ifelse(n_censored > 0L, n_censored / at_risk, 0)
  probability <- c(1, cumprod(1 - hazard))
  function(times, before = FALSE) {
    probability[findInterval(times, distinct, left.open = before) + 1L]
  }
} # /rtemis::censoring_survival

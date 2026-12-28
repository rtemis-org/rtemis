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
  # Share of cases with a time at or after each event time. The count is
  # divided once, so a share of exactly a tenth equals the limit.
  before <- findInterval(events, sort(time), left.open = TRUE)
  at_risk <- (length(time) - before) / length(time)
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
  center <- mean(lp)
  # `coxph()` takes positive weights only. A case of weight 0 adds no event and
  # no risk.
  weights <- weights %||% rep(1, length(lp))
  kept <- weights > 0
  dat <- data.frame(risk = (lp - center)[kept], weights = weights[kept])
  dat[["y"]] <- as_Surv(y)[kept]
  # The scores are given, so the model is their offset alone. `timefix` would
  # merge times that differ by rounding, and the grid of the predictions keeps
  # them apart.
  fit <- survival::coxph(
    y ~ offset(risk),
    data = dat,
    weights = weights,
    ties = "efron",
    control = survival::coxph.control(timefix = FALSE)
  )
  curve <- survival::survfit(
    fit,
    newdata = data.frame(risk = 0),
    se.fit = FALSE,
    censor = FALSE,
    timefix = FALSE
  )
  at_event <- curve[["n.event"]] > 0
  list(
    time = curve[["time"]][at_event],
    cumulative_hazard = curve[["cumhaz"]][at_event],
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
  SurvivalPrediction(
    algorithm = first@algorithm,
    n_models = length(reported),
    risk_score = -event_free_time(survival, times),
    median_time = curve_median(survival, times),
    survival = if (is.null(requested)) survival else average(requested),
    times = first@times,
    time_unit = first@time_unit
  )
} # /rtemis::average_survival_predictions


# %% event_free_time ----
#' Mean event-free time up to the last time of a survival curve
#'
#' The area under the step curve, which is 1 up to the first time. Unlike the
#' risk scores of different fits, it has one meaning for every model.
#'
#' @param survival Numeric matrix: One row per case and one column per time.
#' @param times Numeric vector: Times of the columns.
#'
#' @return Numeric vector, one value per case.
#'
#' @author EDG
#' @keywords internal
#' @noRd
event_free_time <- function(survival, times) {
  widths <- diff(times)
  times[[1L]] +
    as.numeric(survival[, seq_along(widths), drop = FALSE] %*% widths)
} # /rtemis::event_free_time


# %% pool_survival_predictions ----
#' Predictions of different cases by the models of a resampled fit
#'
#' The risk score of the pooled cases is the negative mean event-free time,
#' since the risk scores of different fits have no common reference.
#'
#' @param predictions List of `SurvivalPrediction` objects with equal times.
#'
#' @return `SurvivalPrediction` object: The cases of each element, in order.
#'
#' @author EDG
#' @keywords internal
#' @noRd
pool_survival_predictions <- function(predictions) {
  first <- predictions[[1L]]
  survival <- do.call(rbind, lapply(predictions, function(p) p@survival))
  SurvivalPrediction(
    algorithm = first@algorithm,
    risk_score = -event_free_time(survival, first@times),
    median_time = unlist(lapply(predictions, function(p) p@median_time)),
    survival = survival,
    times = first@times,
    time_unit = first@time_unit
  )
} # /rtemis::pool_survival_predictions


# %% pool_survival_outcomes ----
#' Outcomes of different cases as one vector
#'
#' @param outcomes List of `survival_outcome` vectors or `SurvivalOutcome`
#' objects with one time unit.
#'
#' @return `survival_outcome` vector: The cases of each element, in order.
#'
#' @author EDG
#' @keywords internal
#' @noRd
pool_survival_outcomes <- function(outcomes) {
  survival_outcome(
    unlist(lapply(outcomes, survival_time)),
    unlist(lapply(outcomes, survival_event)),
    time_unit = survival_time_unit(outcomes[[1L]])
  )
} # /rtemis::pool_survival_outcomes


# %% resampled_survival ----
#' Prediction of a resampled survival model
#'
#' The averaged risk score and median time are read at the times of the run,
#' whichever times survival is requested at.
#'
#' @param predict_folds Function of `times` that returns one
#' `SurvivalPrediction` per resample, at the times of the run for NULL.
#' @param type Character \{"avg", "all", "metrics"\}: Form of the result.
#' @param avg_fn Character: Function that averages the curves.
#' @param times Optional Numeric vector: Times survival is requested at.
#'
#' @return `SurvivalPrediction` object, or a list as for the other tasks.
#'
#' @author EDG
#' @keywords internal
#' @noRd
resampled_survival <- function(predict_folds, type, avg_fn, times = NULL) {
  per_fold <- predict_folds(times)
  if (type == "all") {
    return(per_fold)
  }
  average <- function(fn) {
    if (is.null(times)) {
      return(average_survival_predictions(per_fold, fn))
    }
    average_survival_predictions(predict_folds(NULL), fn, requested = per_fold)
  }
  switch(
    type,
    avg = average(avg_fn),
    metrics = list(
      predictions = per_fold,
      mean = average("mean"),
      sd = aggregate_fold_predictions(
        lapply(per_fold, function(x) x@survival),
        "sd"
      )
    )
  )
} # /rtemis::resampled_survival


# %% check_increasing_times ----
#' Require positive times in increasing order
#'
#' @param times Numeric: Requested times.
#'
#' @return NULL, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_increasing_times <- function(times) {
  check_pos_double_vector(times)
  if (is.unsorted(times, strictly = TRUE)) {
    rtemis.core::abort(
      "`times` must be in increasing order without repeats.\n",
      "Use `sort(unique(times))`.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  invisible(NULL)
} # /rtemis::check_increasing_times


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
  check_increasing_times(times)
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
#' @param weights Optional Numeric: Case weights.
#'
#' @return Function of `(times, before)`: the probability of being uncensored
#'   at `times`, or immediately before them where `before` is TRUE.
#'
#' @author EDG
#' @keywords internal
#' @noRd
censoring_survival <- function(y, weights = NULL) {
  time <- survival_time(y)
  censored <- survival_event(y) == 0
  distinct <- sort(unique(time))
  position <- match(time, distinct)
  weights <- weights %||% rep(1, length(time))
  known <- !is.na(position)
  at_each_time <- unname(rowsum(
    cbind(weights * censored, weights)[known, , drop = FALSE],
    position[known]
  ))
  n_censored <- at_each_time[, 1L]
  # The cases with a later time, and those censored at this one. Added rather
  # than subtracted from a total, so that the hazard at the last time is
  # exactly 1 with fractional weights.
  later <- rev(cumsum(rev(at_each_time[, 2L])))[-1L]
  at_risk <- c(later, 0) + n_censored
  # A time with events only has no risk set for censoring and no step.
  hazard <- ifelse(n_censored > 0, n_censored / at_risk, 0)
  probability <- c(1, cumprod(1 - hazard))
  function(times, before = FALSE) {
    probability[findInterval(times, distinct, left.open = before) + 1L]
  }
} # /rtemis::censoring_survival


# %% median_follow_up ----
#' Median follow-up by the reverse Kaplan-Meier estimate
#'
#' The first time by which half of the cases would have been censored, had no
#' event ended their follow-up (Schemper and Smith, 1996).
#'
#' @param y `survival_outcome` vector or `SurvivalOutcome` object.
#'
#' @return Numeric scalar: First observed time with a probability of being
#'   uncensored of at most 0.5; `NA` where it stays above 0.5.
#'
#' @author EDG
#' @keywords internal
#' @noRd
median_follow_up <- function(y) {
  times <- sort(unique(survival_time(y)))
  times[censoring_survival(y)(times) <= 0.5][1L]
} # /rtemis::median_follow_up


# %% kaplan_meier ----
#' Kaplan-Meier estimate with confidence bounds
#'
#' The log-log scale has no bounds for an estimate of 0 or 1. `survfit()`
#' states 1 and 1 for the latter, which would read as a certain estimate; they
#' are NA here.
#'
#' @param y `survival_outcome` vector or `SurvivalOutcome` object.
#'
#' @return data.table with one row per distinct time and columns `time`,
#'   `survival`, `lower`, `upper` (pointwise 95% bounds on the log-log scale),
#'   `n_risk`, `n_event`, and `n_censor`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
kaplan_meier <- function(y) {
  # `timefix = FALSE` keeps the times as recorded, as the baseline hazard does.
  fit <- survival::survfit(
    as_Surv(y) ~ 1,
    conf.type = "log-log",
    timefix = FALSE
  )
  undefined <- fit[["surv"]] == 1
  data.table::data.table(
    time = fit[["time"]],
    survival = fit[["surv"]],
    lower = replace(fit[["lower"]], undefined, NA_real_),
    upper = replace(fit[["upper"]], undefined, NA_real_),
    n_risk = as.integer(fit[["n.risk"]]),
    n_event = as.integer(fit[["n.event"]]),
    n_censor = as.integer(fit[["n.censor"]])
  )
} # /rtemis::kaplan_meier


# %% kaplan_meier_until ----
#' Kaplan-Meier curve from time 0 to a last time
#'
#' @param y `survival_outcome` vector or `SurvivalOutcome` object.
#' @param last Numeric: Last time of the curve.
#'
#' @return data.table, as `kaplan_meier()`: A row at time 0, the rows up to
#'   `last`, and a row at `last` where cases are followed beyond it.
#'
#' @author EDG
#' @keywords internal
#' @noRd
kaplan_meier_until <- function(y, last) {
  curve <- kaplan_meier(y)
  start <- data.table::data.table(
    time = 0,
    survival = 1,
    lower = NA_real_,
    upper = NA_real_,
    n_risk = length(survival_time(y)),
    n_event = 0L,
    n_censor = 0L
  )
  n_beyond <- sum(survival_time(y) > last)
  curve <- rbind(start, curve[curve[["time"]] <= last, ])
  end <- curve[NROW(curve), ]
  if (n_beyond > 0L && end[["time"]] < last) {
    # The estimate is constant from the last step to `last`.
    data.table::set(
      end,
      j = c("time", "n_risk", "n_event", "n_censor"),
      value = list(last, n_beyond, 0L, 0L)
    )
    curve <- rbind(curve, end)
  }
  curve
} # /rtemis::kaplan_meier_until


# %% read_survival ----
#' Predicted survival at times within the stored range
#'
#' Reads between the stored times what `predict()` would return there. A curve
#' of a time distribution is continuous and read on a straight line between two
#' stored times. A curve that steps at event times is read as a step.
#'
#' @param prediction `SurvivalPrediction` object.
#' @param times Numeric: Times up to the last stored one.
#'
#' @return Numeric matrix: One row per case, one column per element of `times`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
read_survival <- function(prediction, times) {
  if (!isTRUE(SURVIVAL_PARTS[[prediction@algorithm]][["extrapolates"]])) {
    return(step_columns(prediction@survival, prediction@times, times))
  }
  stored <- c(0, prediction@times)
  index <- findInterval(times, stored, rightmost.closed = TRUE)
  share <- (times - stored[index]) / (stored[index + 1L] - stored[index])
  after <- prediction@survival[, index, drop = FALSE]
  start <- cbind(1, prediction@survival)[, index, drop = FALSE]
  start + sweep(after - start, 2L, share, `*`)
} # /rtemis::read_survival


# %% kaplan_meier_at ----
#' Kaplan-Meier estimate at one time
#'
#' @param y `survival_outcome` vector or `SurvivalOutcome` object.
#' @param at Numeric: Time.
#'
#' @return Named list: `survival`, `lower`, and `upper` at `at`. All are NA
#'   after the last case is censored, where the estimate is undefined; an
#'   estimate that has reached 0 stays 0.
#'
#' @author EDG
#' @keywords internal
#' @noRd
kaplan_meier_at <- function(y, at) {
  curve <- kaplan_meier(y)
  row <- findInterval(at, curve[["time"]])
  if (row == 0L) {
    return(list(survival = 1, lower = NA_real_, upper = NA_real_))
  }
  estimate <- as.list(curve[row, c("survival", "lower", "upper")])
  if (at > max(curve[["time"]]) && estimate[["survival"]] > 0) {
    return(list(survival = NA_real_, lower = NA_real_, upper = NA_real_))
  }
  estimate
} # /rtemis::kaplan_meier_at

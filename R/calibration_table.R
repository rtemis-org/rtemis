# calibration_table.R
# ::rtemis::
# 2026- EDG rtemis.org

# %% calibration_table ----
#' Predicted and Observed Event Probabilities
#'
#' Compares the probabilities a model predicts with the proportions observed
#' among cases with similar predictions, for a classification or a survival
#' model.
#'
#' @details
#' The cases of a sample are divided into `n_bins` bins of about equal size by
#' their predicted probability. In a well calibrated model, `observed` is close
#' to `predicted` in every bin: of the cases with a predicted probability near
#' 0.3, about 30% have the event. Cases with equal probabilities stay in one
#' bin, so a model that predicts few distinct values, such as a tree, can have
#' fewer bins. [rtemis.draw::draw_calibration()] bins probabilities by the same
#' rule.
#'
#' **Classification.** The event is membership of a class: the positive class
#' of a binary model, and each class in turn, against all others, of a model of
#' more classes. `observed` is the proportion of the bin's cases in the class.
#' Agreement for each class separately does not establish that the predicted
#' probabilities of all classes agree jointly.
#'
#' **Survival.** The event is an event at or before `time`, and the bins are
#' formed at each time. `observed` is 1 minus the Kaplan-Meier estimate of the
#' bin at `time`, which accounts for censored cases and so differs from
#' `n_event / n`. It is NA where the follow-up of the bin ends in censoring
#' before `time`. `predicted` is read from the survival curves the model stores
#' for its samples, at up to 100 times. Between two of them, the continuous
#' curves of AFT and XGBoost are read on a straight line, and the step curves of
#' GLMNET, CART, and Ranger at the earlier one.
#'
#' **Bounds.** `lower` and `upper` are pointwise 95% confidence bounds of
#' `observed`: Clopper-Pearson for a classification, and the Kaplan-Meier bounds
#' on the log-log scale for a survival model, which are undefined for an
#' estimate of 0 or 1. Bounds require that one fitted model predicted each case
#' once. They are NA for pooled resamples, for the calibrated predictions of a
#' resampled model, and for the training sample of a bootstrap resample.
#'
#' **Resampled models.** `variant = "aggregate"` pools the predictions of every
#' outer resample before the bins are formed, and `variant = "per_resample"`
#' forms the bins within each resample, labeled in the `resample` column.
#'
#' A model returned by [calibrate()] stores its predictions before and after
#' calibration, selected with `calibrated`. One calibrated on its own test set
#' stores no calibrated test predictions.
#'
#' @param x `Classification`, `ClassificationRes`, `Survival`, or `SurvivalRes`
#'   object.
#' @param sample Optional Character \{"training", "validation", "test"\}: The
#'   sample to describe. `NULL` describes every stored sample.
#' @param n_bins Integer \[1, Inf): Number of bins.
#' @param variant Character \{"aggregate", "per_resample"\}: For a resampled
#'   model, pooled predictions or the predictions of each resample. An ordinary
#'   model has aggregate predictions only.
#' @param calibrated Logical: If TRUE, use the calibrated predictions of a model
#'   returned by [calibrate()].
#' @param times Optional Numeric vector: For a survival model, increasing times
#'   to compare at, up to the last time the model stores. `NULL` uses the
#'   quartiles of the stored times.
#'
#' @return data.table with columns `sample`; `resample`, for `variant =
#'   "per_resample"`; `class` for a classification, or `time` for a survival
#'   model; `bin`, an integer that increases with the predicted probability;
#'   `predicted`, the mean predicted probability of the bin; `observed`;
#'   `lower`; `upper`; `n`, the number of cases; and `n_event`, the number with
#'   the event, for a survival model by `time`. A classification adds `omitted`,
#'   the number of cases of the sample without a predicted probability, and a
#'   survival model `n_risk`, the number of cases of the bin at risk immediately
#'   before `time`. A resample whose cases are all omitted has one row, with
#'   `bin` NA.
#'
#' @author EDG
#' @export
#' @examples
#' dat <- set_outcome(iris[51:150, ], "Species")
#' dat[["Species"]] <- droplevels(dat[["Species"]])
#' res <- resample(dat, setup_StratSub(n_resamples = 1L, seed = 2026L))
#' mod <- train(
#'   dat[res[[1L]], ],
#'   dat_test = dat[-res[[1L]], ],
#'   hyperparameters = setup_GLM(),
#'   verbosity = 0L
#' )
#' tab <- calibration_table(mod, sample = "training", n_bins = 4L)
#' tab
#' if (interactive()) {
#'   rtemis.draw::draw_scatter(
#'     tab[["predicted"]],
#'     tab[["observed"]],
#'     xlab = "Mean predicted probability",
#'     ylab = "Observed proportion",
#'     xlim = c(0, 1),
#'     ylim = c(0, 1),
#'     diagonal = TRUE
#'   )
#' }
calibration_table <- function(
  x,
  sample = NULL,
  n_bins = 10L,
  variant = "aggregate",
  calibrated = FALSE,
  times = NULL
) {
  survival <- S7_inherits(x, Survival) || S7_inherits(x, SurvivalRes)
  if (
    !survival &&
      !S7_inherits(x, Classification) &&
      !S7_inherits(x, ClassificationRes)
  ) {
    rtemis.core::abort(
      "`x` must be a classification or a survival model.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  n_bins <- check_group_count(n_bins, "n_bins")
  variant <- check_view_variant(x, variant)
  if (!survival && !is.null(times)) {
    rtemis.core::abort(
      "`times` must be NULL for a classification model; it applies to a ",
      "survival model only.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  entries <- stored_samples(x, sample, calibrated)
  if (survival) {
    times <- calibration_times(times, entries[[1L]][["predicted"]])
  } else {
    classes <- unique(unlist(lapply(entries, \(e) colnames(e[["prob"]]))))
    if (is.null(classes)) {
      rtemis.core::abort(
        "`x` must have predicted probabilities; this ",
        x@algorithm,
        " model stores predicted classes only.",
        class = c("rtemis_null_input", "rtemis_input_error")
      )
    }
  }
  out <- data.table::rbindlist(lapply(
    view_units(entries, variant),
    function(unit) {
      bins <- if (survival) {
        survival_calibration_bins(unit, n_bins, times)
      } else {
        classification_calibration_bins(unit, n_bins, classes)
      }
      label_view_rows(bins, unit, variant)
    }
  ))
  out[]
} # /rtemis::calibration_table


# %% calibration_times ----
#' Times at which survival predictions are compared with outcomes
#'
#' @param times Optional Numeric: Requested times.
#' @param prediction `SurvivalPrediction` object with the run's stored times.
#'
#' @return Numeric: `times`, or the quartiles of the stored times for NULL.
#'
#' @author EDG
#' @keywords internal
#' @noRd
calibration_times <- function(times, prediction) {
  stored <- prediction@times
  if (is.null(times)) {
    # Type 1 returns stored times.
    return(unique(stats::quantile(
      stored,
      c(0.25, 0.5, 0.75),
      type = 1L,
      names = FALSE
    )))
  }
  check_increasing_times(times)
  last <- max(stored)
  if (max(times) > last) {
    rtemis.core::abort(
      "`times` must be at most ",
      format_time(last, prediction@time_unit),
      ", the last time this model stores survival at; received ",
      format_time(max(times)),
      ".",
      class = c("rtemis_range_error", "rtemis_input_error")
    )
  }
  as.numeric(times)
} # /rtemis::calibration_times


# %% survival_calibration_bins ----
#' Predicted and observed event probabilities of a survival model by bin
#'
#' @param unit List: One element of `view_units()`.
#' @param n_bins Integer: Number of bins.
#' @param times Numeric: Times to compare at.
#'
#' @return data.table, as `calibration_table()` without its label columns.
#'
#' @author EDG
#' @keywords internal
#' @noRd
survival_calibration_bins <- function(unit, n_bins, times) {
  prediction <- pool_survival_predictions(lapply(unit, `[[`, "predicted"))
  y <- pool_survival_outcomes(lapply(unit, `[[`, "true"))
  bounds <- has_bounds(unit)
  probability <- 1 - read_survival(prediction, times)
  observed_time <- survival_time(y)
  event <- survival_event(y) == 1
  data.table::rbindlist(lapply(seq_along(times), function(j) {
    at <- times[[j]]
    bin <- quantile_group(probability[, j], n_bins)
    data.table::rbindlist(lapply(seq_len(max(bin)), function(b) {
      cases <- bin == b
      estimate <- kaplan_meier_at(y[cases], at)
      data.table::data.table(
        time = at,
        bin = b,
        predicted = mean(probability[cases, j]),
        observed = 1 - estimate[["survival"]],
        # The upper bound of survival is the lower bound of the event.
        lower = if (bounds) 1 - estimate[["upper"]] else NA_real_,
        upper = if (bounds) 1 - estimate[["lower"]] else NA_real_,
        n = sum(cases),
        n_event = sum(cases & event & observed_time <= at),
        n_risk = sum(cases & observed_time >= at)
      )
    }))
  }))
} # /rtemis::survival_calibration_bins


# %% classification_calibration_bins ----
#' Predicted and observed class probabilities by bin
#'
#' @param unit List: One element of `view_units()`.
#' @param n_bins Integer: Number of bins.
#' @param classes Character: Classes the model stores probabilities of.
#'
#' @return data.table, as `calibration_table()` without its label columns.
#'
#' @author EDG
#' @keywords internal
#' @noRd
classification_calibration_bins <- function(unit, n_bins, classes) {
  bounds <- has_bounds(unit)
  true <- unlist(lapply(unit, \(e) as.character(e[["true"]])))
  data.table::rbindlist(lapply(classes, function(class) {
    probability <- unlist(lapply(unit, function(entry) {
      if (is.null(entry[["prob"]])) {
        # A resample without probabilities: its cases are omitted.
        return(rep(NA_real_, length(entry[["true"]])))
      }
      unname(entry[["prob"]][, class])
    }))
    complete <- !is.na(probability) & !is.na(true)
    omitted <- sum(!complete)
    if (!any(complete)) {
      return(data.table::data.table(
        class = class,
        bin = NA_integer_,
        predicted = NA_real_,
        observed = NA_real_,
        lower = NA_real_,
        upper = NA_real_,
        n = 0L,
        n_event = 0L,
        omitted = omitted
      ))
    }
    probability <- probability[complete]
    event <- true[complete] == class
    bin <- quantile_group(probability, n_bins)
    data.table::rbindlist(lapply(seq_len(max(bin)), function(b) {
      cases <- bin == b
      n <- sum(cases)
      n_event <- sum(event[cases])
      interval <- if (bounds) {
        review_binom_interval(n_event, n, level = 0.95)
      } else {
        c(NA_real_, NA_real_)
      }
      data.table::data.table(
        class = class,
        bin = b,
        predicted = mean(probability[cases]),
        observed = n_event / n,
        lower = interval[[1L]],
        upper = interval[[2L]],
        n = n,
        n_event = n_event,
        omitted = omitted
      )
    }))
  }))
} # /rtemis::classification_calibration_bins

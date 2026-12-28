# plot_survival.R
# ::rtemis::
# 2026- EDG rtemis.org

# %% survival_table ----
#' Survival Curves of the Risk Groups of a Survival Model
#'
#' The observed and the predicted survival of groups of cases with similar
#' predicted risk: the data [plot_survival()] draws, as a table.
#'
#' @details
#' The cases of a sample are divided into `n_groups` groups of about equal size
#' by their predicted risk score; group 1 has the lowest risk. Cases with equal
#' risk scores stay in one group, so a model that predicts few distinct values,
#' such as a tree, can have fewer groups. Each group has two curves:
#'
#' - `observed`: the Kaplan-Meier estimate of the group's outcomes, with one
#'   row at time 0 and one at each time with an event or a censoring. `lower`
#'   and `upper` are its pointwise 95% confidence bounds on the log-log scale,
#'   undefined where the estimate is 1 or 0.
#' - `predicted`: the mean of the predicted survival curves of the group's
#'   cases, at time 0 and at the times the model stores.
#'
#' Curves of different groups that lie apart show that the model separates
#' cases by risk. A predicted curve close to the observed curve of its group
#' shows that its probabilities agree with the outcomes; [calibration_table()]
#' compares the two at chosen times.
#'
#' Both curves end at the last time the model stores, or, for the observed
#' curve, at the group's last follow-up where that is earlier.
#'
#' For a resampled model, the groups are formed within each outer resample,
#' since the risk scores of most algorithms are relative to the cases of their
#' own fit. `variant =
#' "aggregate"` pools the cases of each group over the resamples; `variant =
#' "per_resample"` gives the curves of each resample, labeled in the `resample`
#' column.
#'
#' The confidence bounds require that one fitted model predicted each case once.
#' They are NA for pooled resamples, for the calibrated predictions of a
#' resampled model, and for the training sample of a bootstrap resample.
#'
#' @param x `Survival` or `SurvivalRes` object.
#' @param sample Optional Character \{"training", "validation", "test"\}: The
#'   sample whose curves to return. `NULL` returns every stored sample.
#' @param n_groups Integer \[1, Inf): Number of risk groups.
#' @param variant Character \{"aggregate", "per_resample"\}: For a resampled
#'   model, pooled curves or the curves of each resample. An ordinary model has
#'   aggregate curves only.
#' @param calibrated Logical: If TRUE, use the calibrated predictions of a model
#'   returned by [calibrate()].
#'
#' @return data.table with columns `sample`; `resample`, for `variant =
#'   "per_resample"`; `group`, an integer that increases with risk; `curve`,
#'   "observed" or "predicted"; `time`; `survival`; `lower`; `upper`; `n_risk`,
#'   the number of cases at risk immediately before `time`; and `n_censor`, the
#'   number censored at `time`. The last four are NA for a predicted curve.
#'
#' @author EDG
#' @export
#' @examples
#' dat <- set_survival_outcome(
#'   survival::lung[, c("time", "status", "age", "sex", "ph.ecog")] |>
#'     na.omit() |>
#'     transform(status = status == 2),
#'   time = "time",
#'   event = "status",
#'   time_unit = "days"
#' )
#' mod <- train(
#'   dat[1:150, ],
#'   dat_test = dat[151:227, ],
#'   hyperparameters = setup_AFT(),
#'   verbosity = 0L
#' )
#' survival_table(mod, sample = "test")
survival_table <- function(
  x,
  sample = NULL,
  n_groups = 3L,
  variant = "aggregate",
  calibrated = FALSE
) {
  if (!S7_inherits(x, Survival) && !S7_inherits(x, SurvivalRes)) {
    rtemis.core::abort(
      "`x` must be a Survival or SurvivalRes model.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  n_groups <- check_group_count(n_groups, "n_groups")
  variant <- check_view_variant(x, variant)
  entries <- lapply(
    stored_samples(x, sample, calibrated),
    function(entry) {
      entry[["group"]] <- quantile_group(
        entry[["predicted"]]@risk_score,
        n_groups
      )
      entry
    }
  )
  curves <- data.table::rbindlist(lapply(
    view_units(entries, variant),
    function(unit) {
      out <- risk_group_curves(unit, bounds = has_bounds(unit))
      label_view_rows(out, unit, variant)
    }
  ))
  curves[]
} # /rtemis::survival_table


# %% risk_group_curves ----
#' Observed and predicted survival of the risk groups of a sample
#'
#' @param unit List of entries of `stored_samples()`, each with a `group` per
#'   case.
#' @param bounds Logical: If TRUE, include the bounds of the observed curves.
#'
#' @return data.table, as `survival_table()` without its label columns.
#'
#' @author EDG
#' @keywords internal
#' @noRd
risk_group_curves <- function(unit, bounds) {
  prediction <- pool_survival_predictions(lapply(unit, `[[`, "predicted"))
  group <- unlist(lapply(unit, `[[`, "group"))
  y <- pool_survival_outcomes(lapply(unit, `[[`, "true"))
  times <- prediction@times
  data.table::rbindlist(lapply(sort(unique(group)), function(g) {
    cases <- group == g
    observed <- kaplan_meier_until(y[cases], last = times[[length(times)]])
    if (!bounds) {
      data.table::set(observed, j = c("lower", "upper"), value = NA_real_)
    }
    predicted <- data.table::data.table(
      time = c(0, times),
      survival = c(1, colMeans(prediction@survival[cases, , drop = FALSE])),
      lower = NA_real_,
      upper = NA_real_,
      n_risk = NA_integer_,
      n_censor = NA_integer_
    )
    out <- rbind(
      data.table::data.table(
        curve = "observed",
        observed[, names(predicted), with = FALSE]
      ),
      data.table::data.table(curve = "predicted", predicted)
    )
    data.table::data.table(group = g, out)
  }))
} # /rtemis::risk_group_curves


# %% plot_survival ----
#' Plot the Survival Curves of Risk Groups
#'
#' Draws [survival_table()]: the observed and the predicted survival of groups
#' of cases with similar predicted risk.
#'
#' @details
#' Each risk group has one color. The opaque line is the observed Kaplan-Meier
#' curve, with its pointwise 95% confidence band and a tick at each censoring;
#' the half-transparent line is the mean predicted curve. Up to three groups are
#' named by their risk, and more by their number, which increases with risk.
#' Curves of different groups that lie apart show that the model separates cases
#' by risk, and a predicted curve close to its observed one shows that the
#' predicted probabilities agree with the outcomes.
#'
#' The curves of a resampled model pool the cases of its outer resamples and
#' have no confidence band.
#'
#' @param x `Survival` or `SurvivalRes` object.
#' @param sample Optional Character \{"training", "validation", "test"\}: The
#'   sample to draw. `NULL` draws the test sample where the model stores one,
#'   and the training sample otherwise.
#' @param n_groups Integer \[1, Inf): Number of risk groups.
#' @param calibrated Logical: If TRUE, use the calibrated predictions of a model
#'   returned by [calibrate()].
#' @param ... Additional named arguments to [rtemis.draw::draw_survival()].
#'
#' @return An ECharts htmlwidget.
#'
#' @author EDG
#' @export
#' @examplesIf interactive()
#' dat <- set_survival_outcome(
#'   survival::lung[, c("time", "status", "age", "sex", "ph.ecog")] |>
#'     na.omit() |>
#'     transform(status = status == 2),
#'   time = "time",
#'   event = "status",
#'   time_unit = "days"
#' )
#' mod <- train(
#'   dat[1:150, ],
#'   dat_test = dat[151:227, ],
#'   hyperparameters = setup_AFT(),
#'   verbosity = 0L
#' )
#' plot_survival(mod)
plot_survival <- new_generic(
  "plot_survival",
  "x",
  function(x, sample = NULL, n_groups = 3L, calibrated = FALSE, ...) {
    force_supplied()
    S7_dispatch()
  }
) # /rtemis::plot_survival


# %% draw_model_survival ----
#' Draw the survival curves of a model's risk groups
#'
#' @inheritParams plot_survival
#'
#' @return An ECharts htmlwidget.
#'
#' @author EDG
#' @keywords internal
#' @noRd
draw_model_survival <- function(
  x,
  sample = NULL,
  n_groups = 3L,
  calibrated = FALSE,
  ...
) {
  entries <- stored_samples(x, sample, calibrated)
  stored <- vapply(entries, `[[`, character(1L), "sample")
  sample <- if ("test" %in% stored) "test" else stored[[1L]]
  time_unit <- entries[[1L]][["predicted"]]@time_unit
  curves <- survival_table(
    x,
    sample = sample,
    n_groups = n_groups,
    calibrated = calibrated
  )
  n <- max(curves[["group"]])
  labels <- if (n <= 3L) {
    list("All cases", c("Low", "High"), c("Low", "Medium", "High"))[[n]]
  } else {
    paste("Group", seq_len(n))
  }
  if (n %in% 2:3) {
    labels <- paste(labels, "risk")
  }
  curves[["group"]] <- paste0(
    labels[curves[["group"]]],
    ", ",
    curves[["curve"]]
  )
  # The ends reach a contrast of 3:1 on a light and on a dark background, which
  # keeps their curves visible at half opacity.
  colors <- grDevices::colorRampPalette(
    unlist(rtemis_colors[c("blue", "orange", "magenta")])
  )(n)
  args <- utils::modifyList(
    list(
      # One pair per group, in the order of the table's curves.
      palette = c(rbind(colors, paste0(colors, "80"))),
      show_median = FALSE,
      xlab = paste0(
        "Time",
        if (!is.null(time_unit)) paste0(" (", time_unit, ")")
      ),
      title = paste(tools::toTitleCase(sample), "sample")
    ),
    list(...)
  )
  do.call(rtemis.draw::draw_survival, c(list(curves), args))
} # /rtemis::draw_model_survival

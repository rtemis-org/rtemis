# test_SurvivalViews.R
# ::rtemis::
# 2026- EDG rtemis.org

# %% Fixtures ----
# Exponential times whose rate rises with x1.
view_data <- function(n = 240L, seed = 2027L) {
  set.seed(seed)
  x1 <- rnorm(n)
  time <- rexp(n, rate = exp(x1) / 10)
  censoring <- rexp(n, rate = 1 / 30)
  set_survival_outcome(
    data.frame(
      x1 = x1,
      # Rounding creates tied times.
      time = ceiling(pmin(time, censoring)),
      event = time <= censoring
    ),
    time = "time",
    event = "event",
    time_unit = "months"
  )
}

view_dat <- view_data()
view_mod <- train(
  view_dat[1:140, ],
  dat_test = view_dat[141:240, ],
  hyperparameters = setup_AFT(),
  verbosity = 0L
)
view_res <- train(
  view_dat,
  hyperparameters = setup_AFT(),
  outer_resampling_config = setup_KFold(n = 3L),
  verbosity = 0L
)

# %% survival_table ----
test_that("survival_table() has the Kaplan-Meier curve of each risk group", {
  tab <- survival_table(view_mod, sample = "test")
  expect_named(
    tab,
    c(
      "sample",
      "group",
      "curve",
      "time",
      "survival",
      "lower",
      "upper",
      "n_risk",
      "n_censor"
    )
  )
  expect_identical(unique(tab[["group"]]), 1:3)
  # The groups are those of cut() at the quantiles of the risk score.
  risk <- view_mod@predicted_test@risk_score
  group <- as.integer(cut(
    risk,
    stats::quantile(risk, 0:3 / 3),
    include.lowest = TRUE,
    right = FALSE
  ))
  y <- outcome(view_dat[141:240, ])
  horizon <- max(view_mod@predicted_test@times)
  for (g in 1:3) {
    fit <- summary(
      survival::survfit(
        survival::Surv(survival_time(y), survival_event(y))[group == g] ~ 1,
        conf.type = "log-log"
      ),
      times = tab[group == g & curve == "observed" & time > 0][["time"]]
    )
    observed <- tab[group == g & curve == "observed"]
    expect_identical(observed[["time"]][[1L]], 0)
    expect_identical(observed[["survival"]][[1L]], 1)
    expect_lte(max(observed[["time"]]), horizon)
    expect_equal(observed[["survival"]][-1L], fit[["surv"]])
    # `survfit()` states bounds of 1 and 1 for an estimate of 1.
    certain <- fit[["surv"]] == 1
    expect_equal(observed[["lower"]][-1L][!certain], fit[["lower"]][!certain])
    expect_equal(observed[["upper"]][-1L][!certain], fit[["upper"]][!certain])
    expect_true(all(is.na(observed[survival == 1][["lower"]])))
    expect_equal(observed[["n_risk"]][-1L], fit[["n.risk"]])
    # Every case that leaves before the horizon is counted once.
    expect_identical(
      sum(observed[["n_censor"]]),
      sum(
        group == g & survival_event(y) == 0 & survival_time(y) <= horizon
      )
    )
    predicted <- tab[group == g & curve == "predicted"]
    expect_equal(
      predicted[["survival"]][-1L],
      colMeans(view_mod@predicted_test@survival[group == g, ])
    )
    expect_true(all(is.na(predicted[["lower"]])))
  }
}) |>
  suppressWarnings()

test_that("the observed curve reaches the last time where cases are followed beyond it", {
  y <- survival_outcome(c(1, 2, 5, 9), c(TRUE, FALSE, TRUE, TRUE))
  curve <- rtemis:::kaplan_meier_until(y, last = 4)
  expect_identical(curve[["time"]], c(0, 1, 2, 4))
  expect_equal(curve[["survival"]], c(1, 0.75, 0.75, 0.75))
  expect_identical(curve[["n_risk"]], c(4L, 4L, 3L, 2L))
  expect_identical(curve[["n_censor"]], c(0L, 0L, 1L, 0L))
  # No case is followed beyond the last time: no row is added.
  expect_identical(
    rtemis:::kaplan_meier_until(y, last = 20)[["time"]],
    c(0, 1, 2, 5, 9)
  )
})

test_that("quantile_group() keeps equal values together", {
  expect_identical(rtemis:::quantile_group(1:9, 3L), rep(1:3, each = 3L))
  expect_identical(rtemis:::quantile_group(rep(2, 5), 3L), rep(1L, 5L))
  x <- c(0, 0, 0, 0, 0, 0, 1, 2)
  expect_identical(
    rtemis:::quantile_group(x, 4L),
    c(1L, 1L, 1L, 1L, 1L, 1L, 2L, 2L)
  )
})

test_that("a resampled survival_table() groups cases within each resample", {
  pooled <- survival_table(view_res, sample = "test")
  each <- survival_table(view_res, sample = "test", variant = "per_resample")
  expect_false("resample" %in% names(pooled))
  expect_identical(names(each)[1:2], c("sample", "resample"))
  expect_identical(unique(each[["resample"]]), view_res@resample_ids)
  at_start <- function(x) x[curve == "observed" & time == 0]
  # The pooled group holds the cases of that group in every resample.
  expect_identical(
    at_start(pooled)[["n_risk"]],
    at_start(each)[, sum(n_risk), by = "group"][["V1"]]
  )
  expect_true(all(is.na(pooled[["lower"]])))
  between <- function(x) x[curve == "observed" & survival > 0 & survival < 1]
  expect_true(all(is.finite(between(each)[["lower"]])))
  # One resample of the resampled model equals the table of its own model.
  first <- each[resample == view_res@resample_ids[[1L]]][, -"resample"]
  expect_equal(first, survival_table(view_res@models[[1L]], sample = "test"))
})

test_that("survival_table() reads calibrated predictions", {
  calibrated <- calibrate(
    view_mod,
    calibration = view_data(seed = 2028L),
    verbosity = 0L
  )
  before <- survival_table(calibrated, sample = "test")
  after <- survival_table(calibrated, sample = "test", calibrated = TRUE)
  expect_equal(before, survival_table(view_mod, sample = "test"))
  is_observed <- function(x) x[curve == "observed"]
  # An increasing calibration keeps the risk groups.
  expect_equal(is_observed(before), is_observed(after))
  expect_false(isTRUE(all.equal(before, after)))
  expect_error(
    survival_table(view_mod, calibrated = TRUE),
    class = "rtemis_value_error"
  )
})

test_that("bounds are given only where one fit predicted each case once", {
  bootstrapped <- train(
    view_dat,
    hyperparameters = setup_AFT(),
    outer_resampling_config = setup_Bootstrap(n_resamples = 2L),
    verbosity = 0L
  )
  bounded <- function(x, ...) {
    tab <- survival_table(x, variant = "per_resample", ...)
    tab[, any(!is.na(lower)), by = "sample"][["V1"]]
  }
  # The training sample of a bootstrap resample repeats cases.
  expect_identical(bounded(bootstrapped), c(FALSE, TRUE))
  expect_identical(bounded(view_res), c(TRUE, TRUE))
  # Each case of a calibrated resample is predicted by one of several fits.
  calibrated <- calibrate(view_res, verbosity = 0L)
  expect_identical(bounded(calibrated), c(TRUE, TRUE))
  expect_identical(bounded(calibrated, calibrated = TRUE), c(FALSE, FALSE))
})

test_that("survival_table() refuses what it cannot describe", {
  expect_error(survival_table(1), class = "rtemis_type_error")
  expect_error(
    survival_table(view_mod, sample = "validation"),
    "stores no validation"
  )
  expect_error(
    survival_table(view_mod, variant = "per_resample"),
    "requires a resampled model"
  )
  expect_error(survival_table(view_mod, n_groups = 0L), "n_groups")
  expect_error(survival_table(view_mod, n_groups = 2:3), "n_groups")
})

# %% plot_survival ----
test_that("plot_survival() draws two curves per risk group", {
  option <- drawn_option(plot_survival(view_mod))
  names <- unique(unlist(lapply(option[["series"]], `[[`, "name")))
  expect_setequal(
    names,
    c(outer(
      c("Low risk", "Medium risk", "High risk"),
      c("observed", "predicted"),
      paste,
      sep = ", "
    ))
  )
  # `NULL` draws the test sample.
  expect_identical(
    plot_survival(view_mod)[["x"]],
    plot_survival(view_mod, sample = "test")[["x"]]
  )
  expect_s3_class(plot_survival(view_res, n_groups = 1L), "htmlwidget")
  expect_s3_class(plot_survival(view_res, n_groups = 5L), "htmlwidget")
  expect_error(plot_survival(view_mod, n_groups = 0L), "n_groups")
})

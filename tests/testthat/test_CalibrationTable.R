# test_CalibrationTable.R
# ::rtemis::
# 2026- EDG rtemis.org

# %% Fixtures ----
binary_data <- function(n = 300L, seed = 2029L) {
  set.seed(seed)
  x1 <- rnorm(n)
  data.frame(
    x1 = x1,
    x2 = rnorm(n),
    y = factor(ifelse(runif(n) < plogis(x1), "yes", "no"))
  )
}

censored_data <- function(n = 300L, seed = 2030L) {
  set.seed(seed)
  x1 <- rnorm(n)
  time <- rexp(n, rate = exp(x1) / 10)
  censoring <- rexp(n, rate = 1 / 30)
  set_survival_outcome(
    data.frame(
      x1 = x1,
      time = ceiling(pmin(time, censoring)),
      event = time <= censoring
    ),
    time = "time",
    event = "event",
    time_unit = "months"
  )
}

fit <- function(dat, hyperparameters, ...) {
  train(
    dat[1:180, ],
    dat_test = dat[181:300, ],
    hyperparameters = hyperparameters,
    execution_config = setup_SerialExecution(),
    verbosity = 0L,
    ...
  )
}

binary_dat <- binary_data()
binary_mod <- fit(binary_dat, setup_GLM())
survival_dat <- censored_data()
survival_mod <- fit(survival_dat, setup_AFT())

# %% Classification ----
test_that("a classification's bins hold the proportion of the positive class", {
  tab <- calibration_table(binary_mod, sample = "test", n_bins = 5L)
  expect_named(
    tab,
    c(
      "sample",
      "class",
      "bin",
      "predicted",
      "observed",
      "lower",
      "upper",
      "n",
      "n_event",
      "omitted"
    )
  )
  expect_identical(unique(tab[["class"]]), "yes")
  p <- binary_mod@predicted_prob_test[, "yes"]
  event <- binary_dat[["y"]][181:300] == "yes"
  # The bins are those of cut() at the quintiles.
  bin <- cut(
    p,
    stats::quantile(p, 0:5 / 5),
    include.lowest = TRUE,
    right = FALSE,
    labels = FALSE
  )
  expect_equal(tab[["predicted"]], as.numeric(tapply(p, bin, mean)))
  expect_equal(tab[["observed"]], as.numeric(tapply(event, bin, mean)))
  expect_identical(tab[["n"]], as.integer(table(bin)))
  expect_identical(tab[["n_event"]], as.integer(tapply(event, bin, sum)))
  expect_identical(tab[["omitted"]], rep(0L, 5L))
  bounds <- stats::binom.test(tab[["n_event"]][[2L]], tab[["n"]][[2L]])
  expect_equal(
    c(tab[["lower"]][[2L]], tab[["upper"]][[2L]]),
    as.numeric(bounds[["conf.int"]])
  )
})

test_that("the bins are those draw_calibration() draws", {
  # Rounding creates ties at the quantiles.
  mod <- binary_mod
  mod@predicted_prob_test <- round(mod@predicted_prob_test, 1L)
  tab <- calibration_table(mod, sample = "test")
  drawn <- jsonlite::fromJSON(
    rtemis.draw::draw_calibration(
      mod@y_test,
      mod@predicted_prob_test[, "yes"]
    )[["x"]][["build"]][["data"]],
    simplifyVector = TRUE,
    simplifyDataFrame = FALSE
  )[["groups"]][[1L]][["bins"]]
  expect_lt(NROW(tab), 10L)
  expect_equal(tab[["predicted"]], drawn[["probability"]])
  expect_equal(tab[["observed"]], drawn[["observed"]])
  expect_equal(tab[["n"]], drawn[["n"]])
})

test_that("each class of a multiclass model is compared with the rest", {
  skip_if_not_installed("rpart")
  mod <- train(
    iris,
    hyperparameters = setup_CART(),
    execution_config = setup_SerialExecution(),
    verbosity = 0L
  )
  tab <- calibration_table(mod)
  expect_identical(unique(tab[["class"]]), levels(iris[["Species"]]))
  # A tree is calibrated on its training set, leaf by leaf.
  expect_equal(tab[["predicted"]], tab[["observed"]])
  expect_identical(tab[, sum(n), by = "class"][["V1"]], rep(150L, 3L))
  expect_identical(tab[, sum(n_event), by = "class"][["V1"]], rep(50L, 3L))
})

test_that("cases without a probability are counted, not dropped in silence", {
  mod <- train(
    binary_dat,
    hyperparameters = setup_GLM(),
    outer_resampling_config = setup_KFold(n_resamples = 3L),
    execution_config = setup_SerialExecution(),
    verbosity = 0L
  )
  whole <- calibration_table(mod, sample = "test")
  expect_identical(sum(whole[["n"]]), 300L)
  expect_true(all(is.na(whole[["lower"]])))
  prob <- mod@predicted_prob_test
  n_missing <- NROW(prob[[2L]])
  prob[2L] <- list(NULL)
  mod@predicted_prob_test <- prob
  pooled <- calibration_table(mod, sample = "test")
  expect_identical(unique(pooled[["omitted"]]), n_missing)
  expect_identical(sum(pooled[["n"]]), 300L - n_missing)
  each <- calibration_table(mod, sample = "test", variant = "per_resample")
  second <- each[resample == mod@resample_ids[[2L]]]
  expect_identical(second[["bin"]], NA_integer_)
  expect_identical(second[["omitted"]], n_missing)
  expect_identical(second[["class"]], "yes")
  expect_true(all(is.finite(each[!is.na(bin)][["lower"]])))
  mod@predicted_prob_test[] <- list(NULL)
  expect_error(
    calibration_table(mod, sample = "test"),
    "must have predicted probabilities"
  )
})

# %% Survival ----
test_that("a survival model's bins hold 1 minus the Kaplan-Meier estimate", {
  at <- survival_mod@predicted_test@times[c(5L, 12L)]
  tab <- calibration_table(
    survival_mod,
    sample = "test",
    n_bins = 4L,
    times = at
  )
  expect_named(
    tab,
    c(
      "sample",
      "time",
      "bin",
      "predicted",
      "observed",
      "lower",
      "upper",
      "n",
      "n_event",
      "n_risk"
    )
  )
  y <- outcome(survival_dat[181:300, ])
  for (j in 1:2) {
    p <- 1 - survival_mod@predicted_test@survival[, c(5L, 12L)[[j]]]
    bin <- cut(
      p,
      stats::quantile(p, 0:4 / 4),
      include.lowest = TRUE,
      right = FALSE,
      labels = FALSE
    )
    rows <- tab[time == at[[j]]]
    expect_equal(rows[["predicted"]], as.numeric(tapply(p, bin, mean)))
    for (b in 1:4) {
      km <- summary(
        survival::survfit(
          survival::Surv(survival_time(y), survival_event(y))[bin == b] ~ 1,
          conf.type = "log-log"
        ),
        times = at[[j]]
      )
      expect_equal(rows[["observed"]][[b]], 1 - km[["surv"]])
      expect_equal(rows[["lower"]][[b]], 1 - km[["upper"]])
      expect_equal(rows[["upper"]][[b]], 1 - km[["lower"]])
      expect_equal(
        rows[["n_risk"]][[b]],
        sum(bin == b & survival_time(y) >= at[[j]])
      )
      expect_equal(
        rows[["n_event"]][[b]],
        sum(bin == b & survival_event(y) == 1 & survival_time(y) <= at[[j]])
      )
    }
  }
})

test_that("a time between the stored ones is read as predict() returns it", {
  new <- features(survival_dat[181:300, ])
  stored <- survival_mod@predicted_test@times
  between <- (utils::head(stored, -1L) + utils::tail(stored, -1L)) / 2
  at <- c(stored[[1L]] / 2, between[c(5L, 20L)], max(stored))
  read <- rtemis:::read_survival(survival_mod@predicted_test, at)
  exact <- predict(survival_mod, new, times = at)@survival
  # Between event times one month apart, a straight line follows the curve.
  expect_lt(max(abs(colMeans(read - exact))), 0.01)
  # At a stored time the reading is the stored value.
  expect_equal(
    rtemis:::read_survival(survival_mod@predicted_test, stored),
    survival_mod@predicted_test@survival,
    ignore_attr = TRUE
  )
  tab <- calibration_table(survival_mod, sample = "test", times = at)
  expect_identical(unique(tab[["time"]]), at)

  skip_if_not_installed("rpart")
  tree <- fit(survival_dat, setup_CART())
  stored <- tree@predicted_test@times
  # Every event time of this training set is stored, so the step is exact.
  at <- (stored[[5L]] + stored[[6L]]) / 2
  expect_equal(
    rtemis:::read_survival(tree@predicted_test, at),
    predict(tree, new, times = at)@survival,
    ignore_attr = TRUE
  )
})

test_that("the observed proportion is undefined after the follow-up of a bin", {
  at <- rtemis:::kaplan_meier_at
  y <- survival_outcome(c(2, 4, 6), c(TRUE, FALSE, FALSE))
  expect_identical(at(y, 1)[["survival"]], 1)
  expect_equal(at(y, 3)[["survival"]], 2 / 3)
  expect_equal(at(y, 6)[["survival"]], 2 / 3)
  expect_identical(at(y, 7)[["survival"]], NA_real_)
  # Where the last case has the event, the estimate stays 0.
  y <- survival_outcome(c(2, 4), c(TRUE, TRUE))
  expect_identical(at(y, 7)[["survival"]], 0)
})

test_that("the default times are the quartiles of the stored ones", {
  stored <- survival_mod@predicted_test@times
  tab <- calibration_table(survival_mod, sample = "test")
  expect_length(unique(tab[["time"]]), 3L)
  expect_true(all(tab[["time"]] %in% stored))
})

test_that("a resampled survival model is pooled or described by resample", {
  mod <- train(
    survival_dat,
    hyperparameters = setup_AFT(),
    outer_resampling_config = setup_KFold(n_resamples = 3L),
    execution_config = setup_SerialExecution(),
    verbosity = 0L
  )
  pooled <- calibration_table(mod, sample = "test", n_bins = 4L)
  expect_identical(pooled[, sum(n), by = "time"][["V1"]], rep(300L, 3L))
  expect_true(all(is.na(pooled[["lower"]])))
  each <- calibration_table(
    mod,
    sample = "test",
    n_bins = 4L,
    variant = "per_resample"
  )
  first <- each[resample == mod@resample_ids[[1L]]][, -"resample"]
  expect_equal(
    first,
    calibration_table(mod@models[[1L]], sample = "test", n_bins = 4L)
  )
})

test_that("calibration moves the predictions toward the observed proportions", {
  overconfident <- survival_mod
  # Survival predictions pushed toward 0 and 1 on the log-hazard scale.
  prediction <- overconfident@predicted_test
  prediction@survival <- prediction@survival^3
  overconfident@predicted_test <- prediction
  error <- function(tab) mean(abs(tab[["predicted"]] - tab[["observed"]]))
  read <- function(x, ...) {
    calibration_table(x, sample = "test", n_bins = 3L, ...)
  }
  expect_gt(error(read(overconfident)), 2 * error(read(survival_mod)))
  calibrated <- calibrate(
    survival_mod,
    calibration = censored_data(seed = 2031L),
    verbosity = 0L
  )
  expect_equal(read(calibrated), read(survival_mod))
  expect_false(isTRUE(all.equal(
    read(calibrated, calibrated = TRUE),
    read(calibrated)
  )))
})

# %% Refusals ----
test_that("calibration_table() refuses what it cannot describe", {
  regression <- fit(
    data.frame(x1 = rnorm(300), y = rnorm(300)),
    setup_GLM()
  )
  expect_error(calibration_table(regression), class = "rtemis_type_error")
  expect_error(
    calibration_table(binary_mod, times = 5),
    "`times` must be NULL for a classification"
  )
  expect_error(calibration_table(survival_mod, times = 1e6), "at most")
  expect_error(
    calibration_table(survival_mod, times = c(5, 5)),
    "increasing order"
  )
  expect_error(calibration_table(survival_mod, times = -1), "times")
  expect_error(
    calibration_table(binary_mod, variant = "per_resample"),
    "requires a resampled model"
  )
  expect_error(calibration_table(binary_mod, n_bins = 0L), "n_bins")
  expect_error(
    calibration_table(binary_mod, calibrated = TRUE),
    "requires a calibrated model"
  )
  expect_error(
    calibration_table(binary_mod, sample = "validation"),
    "stores no validation"
  )
})

# test-observed_predicted.R
# ::rtemis::
# 2026- EDG rtemis.org

# Data ----
op_data <- function(n, seed = 2026L) {
  set.seed(seed)
  x <- stats::rnorm(n)
  data.frame(x = x, y = 2 * x + stats::rnorm(n))
}

op_model <- function(n = 300L, ...) {
  train(op_data(n), hyperparameters = setup_GLM(), verbosity = 0L, ...)
}


# Structure ----
test_that("observed_predicted_table() returns every pair without max_points", {
  mod <- op_model(dat_test = op_data(50L, 1L))
  out <- observed_predicted_table(mod)
  expect_named(out, c("points", "summary", "fits"))
  for (part in out) {
    expect_true(data.table::is.data.table(part))
  }
  predictions <- get_predictions(mod)
  expect_identical(out[["points"]][["sample"]], predictions[["sample"]])
  expect_equal(out[["points"]][["observed"]], predictions[["true"]])
  expect_equal(out[["points"]][["predicted"]], predictions[["predicted"]])
  expect_identical(out[["summary"]][["sample"]], c("training", "test"))
  expect_identical(out[["summary"]][["n"]], c(300L, 50L))
  expect_identical(out[["summary"]][["n_points"]], c(300L, 50L))
  expect_identical(
    observed_predicted_table(mod, "test")[["summary"]][["sample"]],
    "test"
  )
})


# Line ----
test_that("the line and R-squared are those of lm() on every case", {
  mod <- op_model(2000L)
  d <- get_predictions(mod, "training")
  reference <- stats::lm(predicted ~ true, d)
  out <- observed_predicted_table(mod, max_points = 100L, seed = 1L)
  s <- out[["summary"]]
  expect_equal(
    c(s[["intercept"]], s[["slope"]]),
    unname(stats::coef(reference))
  )
  expect_equal(s[["sigma"]], stats::sigma(reference))
  expect_equal(s[["rsq"]], summary(reference)[["r.squared"]])
  fits <- out[["fits"]]
  expect_identical(NROW(fits), 200L)
  expect_equal(range(fits[["observed"]]), range(d[["true"]]))
  band <- stats::predict(
    reference,
    data.frame(true = fits[["observed"]]),
    interval = "confidence"
  )
  expect_equal(fits[["fitted"]], unname(band[, "fit"]))
  expect_equal(fits[["lower"]], unname(band[, "lwr"]))
  expect_equal(fits[["upper"]], unname(band[, "upr"]))
})


# Sampling ----
test_that("max_points bounds the points and keeps the extremes", {
  mod <- op_model(2000L)
  full <- observed_predicted_table(mod)
  out <- observed_predicted_table(mod, max_points = 100L, seed = 7L)
  points <- out[["points"]]
  s <- out[["summary"]]
  expect_identical(s[["n"]], 2000L)
  expect_identical(s[["n_points"]], NROW(points))
  expect_gte(NROW(points), 100L)
  expect_lte(NROW(points), 104L)
  expect_identical(
    range(points[["observed"]]),
    range(full[["points"]][["observed"]])
  )
  expect_identical(
    range(points[["predicted"]]),
    range(full[["points"]][["predicted"]])
  )
  # Everything but the points is independent of max_points.
  expect_identical(out[["fits"]], full[["fits"]])
  expect_identical(
    s[, !"n_points"],
    full[["summary"]][, !"n_points"]
  )
  # Points are pairs of the model.
  expect_true(all(
    paste(points[["observed"]], points[["predicted"]]) %in%
      paste(full[["points"]][["observed"]], full[["points"]][["predicted"]])
  ))
})

test_that("each sample has its own share of points", {
  mod <- op_model(2000L, dat_test = op_data(200L, 1L))
  s <- observed_predicted_table(mod, max_points = 100L, seed = 1L)[["summary"]]
  expect_true(all(s[["n_points"]] >= 100L & s[["n_points"]] <= 104L))
})

test_that("a seed repeats the points and leaves the session's RNG alone", {
  mod <- op_model(1000L)
  set.seed(99L)
  before <- .Random.seed
  a <- observed_predicted_table(mod, max_points = 50L, seed = 3L)
  expect_identical(.Random.seed, before)
  b <- observed_predicted_table(mod, max_points = 50L, seed = 3L)
  expect_identical(a, b)
  other <- observed_predicted_table(mod, max_points = 50L, seed = 4L)
  expect_false(identical(a[["points"]], other[["points"]]))
})


# Resampled models ----
test_that("the resamples of a resampled model are pooled within a sample", {
  mod <- op_model(120L, outer_resampling_config = setup_KFold(3L))
  out <- observed_predicted_table(mod)
  s <- out[["summary"]]
  expect_identical(s[["sample"]], c("training", "test"))
  expect_identical(s[["n"]], c(240L, 120L))
  plotted <- regression_plot_data(mod, labelify = FALSE)
  expect_equal(out[["points"]][["observed"]], plotted[["true"]])
  expect_equal(out[["points"]][["predicted"]], plotted[["predicted"]])
})


# Incomplete pairs and undefined lines ----
test_that("incomplete pairs are left out and counted", {
  out <- observed_predicted_sample(
    "test",
    c(1, 2, NA, 4, 5),
    c(1, NaN, 3, 4.5, Inf),
    NULL
  )
  expect_identical(out[["summary"]][["n"]], 2L)
  expect_identical(out[["summary"]][["n_missing"]], 3L)
  expect_identical(out[["points"]][["observed"]], c(1, 4))
  expect_true(is.na(out[["summary"]][["rsq"]]))
  expect_identical(NROW(out[["fits"]]), 0L)
})

test_that("a sample without a line has points and no fit", {
  constant <- observed_predicted_sample("test", rep(1, 5), 1:5 + 0, NULL)
  expect_identical(NROW(constant[["points"]]), 5L)
  expect_true(is.na(constant[["summary"]][["slope"]]))
  expect_identical(NROW(constant[["fits"]]), 0L)
  none <- observed_predicted_sample("test", c(NA, NA) + 0, c(1, 2), 2L)
  expect_identical(none[["summary"]][["n"]], 0L)
  expect_true(is.na(none[["summary"]][["min_observed"]]))
  flat <- observed_predicted_sample("test", 1:5 + 0, rep(2, 5), NULL)
  expect_identical(flat[["summary"]][["slope"]], 0)
  expect_true(is.na(flat[["summary"]][["rsq"]]))
})


# Input checks ----
test_that("observed_predicted_table() checks its input", {
  mod <- op_model(50L)
  expect_error(observed_predicted_table(1L), class = "rtemis_type_error")
  expect_error(
    observed_predicted_table(mod, max_points = 1L),
    class = "rtemis_value_error"
  )
  expect_error(observed_predicted_table(mod, max_points = c(5L, 6L)))
  expect_error(observed_predicted_table(mod, seed = c(1L, 2L)))
  expect_error(observed_predicted_table(mod, seed = 1.5))
  expect_error(
    observed_predicted_table(mod, "validation"),
    class = "rtemis_value_error"
  )
})

# test_Calibration.R
# ::rtemis::
# EDG rtemis.org

# Key
# {Algorithm}[method]<Class> Further conditions

# Setup ----
# library(rtemis)
# library(testthat)
library(data.table)

# Data ----
## Regression Data ----
n <- 400
x <- rnormmat(n, 5, seed = 2025)
g <- factor(sample(c("A", "B"), n, replace = TRUE))
y <- x[, 3] + x[, 5] + ifelse(g == "A", 2, -1) + rnorm(n)
datr <- data.table(x, g, y)
resr <- resample(datr)
datr_train <- datr[resr[["Fold_1"]], ]
datr_test <- datr[-resr[["Fold_1"]], ]

## Classification Data ----
### Binary ----
datc2 <- data.frame(
  gn = factor(sample(c("alpha", "beta", "gamma"), 100, replace = TRUE)),
  iris[51:150, ]
)
datc2[["Species"]] <- factor(datc2[["Species"]])
resc2 <- resample(datc2)
datc2_train <- datc2[resc2[["Fold_1"]], ]
datc2_test <- datc2[-resc2[["Fold_1"]], ]

### 3-class ----
datc3 <- iris
resc3 <- resample(datc3)
datc3_train <- datc3[resc3[["Fold_1"]], ]
datc3_test <- datc3[-resc3[["Fold_1"]], ]

### Miscalibrated binary scores ----
# A well-ranked but badly scaled score: cubing a calibrated probability leaves
# the ordering untouched and the magnitudes wrong, which is exactly the input
# calibration exists for. Ranking is preserved, so AUC of the raw score is the
# ceiling any monotonic calibrator can reach and the floor it must not fall
# below.
miscalibrated_scores <- function(n = 600L, seed = 2026L) {
  set.seed(seed)
  x <- rnorm(n)
  p_true <- plogis(1.5 * x)
  y <- rbinom(n, 1L, p_true)
  list(
    score = p_true^3,
    labels = factor(
      ifelse(y == 1L, "pos", "neg"),
      levels = c("neg", "pos")
    ),
    y = y
  )
}

auc_of <- function(score, y) {
  n1 <- sum(y == 1L)
  n0 <- sum(y == 0L)
  r <- rank(score)
  (sum(r[y == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

brier_of <- function(p, y) mean((p - y)^2)

log_loss_of <- function(p, y) {
  pc <- pmin(pmax(p, 1e-15), 1 - 1e-15)
  -mean(y * log(pc) + (1 - y) * log(1 - pc))
}

# Fit a calibrator on (score, labels).
calibrator_fit <- function(hyperparameters, dat) {
  train(
    data.table(
      predicted_probabilities = dat[["score"]],
      true_labels = dat[["labels"]]
    ),
    hyperparameters = hyperparameters,
    verbosity = 0L
  )
}

# Calibrated probabilities of a fitted calibrator at `newscore`.
calibrated_at <- function(mod, newscore) {
  as.numeric(rtemis:::positive_prob(predict(
    mod,
    data.frame(predicted_probabilities = newscore)
  )))
}

# Fit a calibrator on (score, labels) and return the calibrated probabilities.
calibrated_probs <- function(hyperparameters, dat, newscore = NULL) {
  calibrated_at(
    calibrator_fit(hyperparameters, dat),
    if (is.null(newscore)) dat[["score"]] else newscore
  )
}

# MonotonicHAL calibrated probabilities on `miscalibrated_scores()`, from one
# fit per smoothness order, made on first use and shared by the property tests.
# The default configuration is smoothness order 1.
.mhal_fits <- new.env(parent = emptyenv())
mhal_probs <- function(order = 1L, newscore = NULL) {
  key <- as.character(order)
  if (is.null(.mhal_fits[[key]])) {
    .mhal_fits[[key]] <- calibrator_fit(
      setup_MonotonicHAL(smoothness_orders = order, seed = 2026L),
      miscalibrated_scores()
    )
  }
  calibrated_at(
    .mhal_fits[[key]],
    if (is.null(newscore)) miscalibrated_scores()[["score"]] else newscore
  )
}


# MonotonicHAL calibration properties ----
## Monotonicity ----
test_that("MonotonicHAL calibration is monotonic on a dense grid", {
  skip_if_not_installed("hal9001")
  # The invariant the algorithm exists for, tested directly rather than
  # through a proxy. The grid extends past the observed score range on both
  # sides, so extrapolation beyond the training support is covered too: the
  # basis functions are constant out there, and a constant tail is still
  # non-decreasing. Both smoothness orders are checked, since they build
  # different bases -- indicators at 0, hinges at 1 -- and only the
  # non-negative coefficients make either of them monotonic.
  dat <- miscalibrated_scores()
  lo <- min(dat[["score"]])
  hi <- max(dat[["score"]])
  pad <- 0.05 * (hi - lo)
  grid <- seq(lo - pad, hi + pad, length.out = 1000L)
  for (order in c(0L, 1L)) {
    calibrated <- mhal_probs(order, grid)
    expect_true(all(diff(calibrated) >= -1e-10))
  }
})

test_that("MonotonicHAL calibration inverts no ranks on observed scores", {
  skip_if_not_installed("hal9001")
  # Same guarantee read on the actual calibration scores rather than a grid.
  # Ties are expected -- at smoothness_orders = 0 the map is a step function
  # and flat stretches are the point -- so only strict decreases fail.
  dat <- miscalibrated_scores()
  for (order in c(0L, 1L)) {
    calibrated <- mhal_probs(order)
    ordered <- calibrated[order(dat[["score"]])]
    expect_true(all(diff(ordered) >= -1e-10))
  }
})

test_that("MonotonicHAL calibration does not degrade AUC", {
  skip_if_not_installed("hal9001")
  # A monotonic map cannot reorder, but a piecewise-constant one merges
  # distinct scores into ties, and ties legitimately cost trapezoidal AUC.
  # The assertion is therefore one-sided: calibration may raise AUC, and must
  # not lower it by more than tie-breaking accounts for. A large drop would
  # mean the fit had flattened away real signal.
  dat <- miscalibrated_scores()
  baseline <- auc_of(dat[["score"]], dat[["y"]])
  for (order in c(0L, 1L)) {
    calibrated <- mhal_probs(order)
    expect_gte(auc_of(calibrated, dat[["y"]]), baseline - 0.01)
  }
  # At the default order the map is strictly increasing, so ranks survive
  # intact and AUC is carried through exactly.
  expect_identical(
    setup_MonotonicHAL(seed = 2026L),
    setup_MonotonicHAL(smoothness_orders = 1L, seed = 2026L)
  )
  default_cal <- mhal_probs()
  expect_equal(auc_of(default_cal, dat[["y"]]), baseline, tolerance = 1e-8)
})

## Calibration improves ----
test_that("MonotonicHAL calibration improves Brier score and log loss", {
  skip_if_not_installed("hal9001")
  dat <- miscalibrated_scores()
  calibrated <- mhal_probs()
  expect_lt(
    brier_of(calibrated, dat[["y"]]),
    brier_of(dat[["score"]], dat[["y"]])
  )
  expect_lt(
    log_loss_of(calibrated, dat[["y"]]),
    log_loss_of(dat[["score"]], dat[["y"]])
  )
})

## No boundary degeneracy ----
test_that("Neither calibrator returns an exact 0 or 1", {
  skip_if_not_installed("hal9001")
  # A calibrated probability of exactly 0 or 1 asserts certainty and makes log
  # loss infinite for a single case there whose label disagrees. MonotonicHAL
  # fits on the logit scale and cannot reach either endpoint; Isotonic would
  # otherwise fit a uniformly-labeled block at exactly 0 or 1 and is bounded
  # away from both. This is a regression test for that failure mode.
  dat <- miscalibrated_scores()
  for (calibrated in list(
    mhal_probs(),
    calibrated_probs(setup_Isotonic(), dat)
  )) {
    expect_true(all(calibrated > 0))
    expect_true(all(calibrated < 1))
  }
})

test_that("Isotonic bounds probabilities by the calibration set size", {
  # The bound is 1 / (2 * n): half a case, the finest distinction n cases can
  # support. A perfectly separated input is the case that reaches it, since
  # every block is uniformly labeled.
  n <- 60L
  score <- seq(0.01, 0.99, length.out = n)
  labels <- factor(
    rep(c("neg", "pos"), each = n / 2L),
    levels = c("neg", "pos")
  )
  calibrated <- calibrated_probs(
    setup_Isotonic(),
    list(score = score, labels = labels)
  )
  eps <- 1 / (2 * n)
  expect_gte(min(calibrated), eps)
  expect_lte(max(calibrated), 1 - eps)
  # Bounding moves only the saturated blocks, so the map stays non-decreasing.
  expect_true(all(diff(calibrated) >= -1e-10))
})

test_that("Isotonic regression fits are not bounded", {
  # The bound is a statement about probabilities, so a regression outcome --
  # on its own scale -- must pass through untouched.
  set.seed(2026)
  x <- seq(0, 1, length.out = 100L)
  mod <- train(
    data.table(x = x, y = 5 * x + rnorm(100L, sd = 0.1)),
    hyperparameters = setup_Isotonic(),
    verbosity = 0L
  )
  predicted <- as.numeric(predict(mod, data.frame(x = x)))
  expect_gt(max(predicted), 1)
})

# LogisticCalibration ----
# Labels are drawn from the probability `a + b * logit(score)`, so the
# distortion is known.
distorted_scores <- function(n, intercept = 0, slope = 1, seed = 2026L) {
  set.seed(seed)
  score <- plogis(rnorm(n, sd = 1.5))
  y <- rbinom(n, 1L, plogis(intercept + slope * qlogis(score)))
  list(
    score = score,
    labels = factor(ifelse(y == 1L, "pos", "neg"), levels = c("neg", "pos")),
    y = y
  )
}

test_that("LogisticCalibration maximizes the likelihood of Platt's outcomes", {
  dat <- distorted_scores(300L, intercept = 0.5, slope = 0.6)
  fit <- calibrator_fit(setup_LogisticCalibration(), dat)
  # An independent optimizer on the likelihood as Platt (1999) states it.
  n1 <- sum(dat[["y"]] == 1L)
  n0 <- sum(dat[["y"]] == 0L)
  target <- ifelse(dat[["y"]] == 1L, (n1 + 1) / (n1 + 2), 1 / (n0 + 2))
  z <- qlogis(pmin(pmax(dat[["score"]], 1 / 600), 1 - 1 / 600))
  negative_log_likelihood <- function(b) {
    eta <- b[[1L]] + b[[2L]] * z
    -sum(target * eta - log1p(exp(eta)))
  }
  best <- optim(
    c(0, 1),
    negative_log_likelihood,
    method = "BFGS",
    control = list(reltol = 1e-14)
  )[["par"]]
  expect_equal(c(fit@model@intercept, fit@model@slope), best, tolerance = 1e-4)
  expect_identical(fit@model@bound, 1 / 600)
  expect_equal(
    calibrated_at(fit, dat[["score"]]),
    plogis(best[[1L]] + best[[2L]] * z),
    tolerance = 1e-4
  )
})

test_that("LogisticCalibration recovers a known distortion", {
  dat <- distorted_scores(20000L, intercept = -0.7, slope = 0.5)
  fit <- calibrator_fit(setup_LogisticCalibration(), dat)
  expect_equal(fit@model@intercept, -0.7, tolerance = 0.1)
  expect_equal(fit@model@slope, 0.5, tolerance = 0.1)
})

test_that("LogisticCalibration keeps the order of the cases", {
  dat <- distorted_scores(300L, slope = 2)
  grid <- seq(0, 1, length.out = 501L)
  calibrated <- calibrated_probs(setup_LogisticCalibration(), dat, grid)
  expect_true(all(diff(calibrated) >= 0))
  expect_true(all(calibrated > 0 & calibrated < 1))
  # Strictly increasing within the bound, equal beyond it.
  inside <- grid > 1 / 600 & grid < 1 - 1 / 600
  expect_true(all(diff(calibrated[inside]) > 0))
  expect_identical(
    calibrated_probs(setup_LogisticCalibration(), dat, c(0, 1e-9)),
    rep(calibrated[[1L]], 2L)
  )
})

test_that("LogisticCalibration fits scores of 0 and 1 and separated classes", {
  dat <- list(
    score = rep(c(0, 1), each = 20L),
    labels = factor(rep(c("neg", "pos"), each = 20L))
  )
  calibrated <- expect_silent(
    calibrated_probs(setup_LogisticCalibration(), dat, c(0, 1))
  )
  # The estimates reproduce the smoothed outcomes.
  expect_equal(calibrated, c(1 / 22, 21 / 22), tolerance = 1e-6)
})

test_that("LogisticCalibration never reverses the order of the cases", {
  dat <- distorted_scores(300L, slope = -1)
  expect_warning(
    fit <- calibrator_fit(setup_LogisticCalibration(), dat),
    "same for every case.*do not go with more cases"
  )
  expect_identical(fit@model@slope, 0)
  calibrated <- calibrated_at(fit, c(0.1, 0.9))
  expect_identical(calibrated[[1L]], calibrated[[2L]])
  expect_equal(calibrated[[1L]], mean(dat[["y"]]), tolerance = 0.01)
  # A model without splits gives every case the same probability.
  dat[["score"]] <- rep(0.3, 300L)
  expect_warning(
    fit <- calibrator_fit(setup_LogisticCalibration(), dat),
    "same for every case.*are all equal"
  )
  expect_identical(fit@model@slope, 0)
})

test_that("LogisticCalibration takes one probability and two classes", {
  hyperparameters <- setup_LogisticCalibration()
  dat <- distorted_scores(60L)
  fit <- calibrator_fit(hyperparameters, dat)
  expect_error(
    calibrated_at(fit, 1.2),
    "predicted_probabilities.*between 0 and 1"
  )
  expect_error(
    calibrator_fit(
      hyperparameters,
      modifyList(dat, list(score = qlogis(dat[["score"]])))
    ),
    "predicted_probabilities.*between 0 and 1"
  )
  expect_error(
    train(datc2, hyperparameters = hyperparameters, verbosity = 0L),
    class = "rtemis_dim_error"
  )
  expect_error(
    train(
      datc3[, c("Sepal.Length", "Species")],
      hyperparameters = hyperparameters,
      verbosity = 0L
    ),
    "multiclass"
  )
  expect_error(
    train(datr[, c("V1", "y")], hyperparameters = hyperparameters),
    class = "rtemis_unsupported_error"
  )
  expect_error(
    train(
      data.frame(p = dat[["score"]], y = dat[["labels"]]),
      hyperparameters = hyperparameters,
      weights = rep(2, 60L),
      verbosity = 0L
    ),
    class = "rtemis_unsupported_error"
  )
})

test_that("calibrate() takes LogisticCalibration for one and for resampled models", {
  dat <- data.frame(x1 = rnorm(400L), x2 = rnorm(400L))
  dat[["y"]] <- factor(rbinom(400L, 1L, plogis(dat[["x1"]])))
  mod <- train(dat[1:200, ], hyperparameters = setup_CART(), verbosity = 0L)
  cal <- calibrate(
    mod,
    setup_LogisticCalibration(),
    calibration = dat[201:400, ],
    verbosity = 0L
  )
  expect_identical(cal@calibrator, "LogisticCalibration")
  expect_identical(to_json(cal)[["calibrator"]], "LogisticCalibration")
  file <- withr::local_tempfile(fileext = ".rds")
  saveRDS(cal, file)
  newdata <- features(dat[1:20, ])
  expect_identical(predict(readRDS(file), newdata), predict(cal, newdata))
  # One predictor carries the whole deviation from the baseline.
  explanation <- explain(
    cal@calibration_model,
    newdata = data.frame(predicted_probabilities = c(0.2, 0.8)),
    background = data.frame(predicted_probabilities = seq(0.1, 0.9, 0.1)),
    verbosity = 0L
  )
  expect_identical(explanation@estimator, "KernelSHAP")
  expect_true(explanation@exact)

  resmod <- train(
    dat,
    hyperparameters = setup_GLM(),
    outer_resampling_config = setup_KFold(n_resamples = 3L, seed = 1L),
    execution_config = setup_SerialExecution(),
    verbosity = 0L
  )
  rescal <- calibrate(
    resmod,
    setup_LogisticCalibration(),
    resampler_config = setup_KFold(n_resamples = 3L, seed = 1L),
    verbosity = 0L
  )
  expect_identical(rescal@calibrator, "LogisticCalibration")
  expect_s7_class(
    get_metrics(rescal, "test", calibrated = TRUE),
    ClassificationMetricsRes
  )
})

## Isotonic equivalence ----
test_that("Unpenalized MonotonicHAL at order 0 approximates Isotonic", {
  skip_if_not_installed("hal9001")
  # hal9001 documents that a monotonic HAL with smoothness_orders = 0 and the
  # lasso penalty removed is the NPMLE over the monotonic class, which is what
  # isotonic regression computes. The two agree in the interior but cannot
  # agree at the boundary: isotonic reaches exactly 0 and 1, and a logit-scale
  # fit never does. The tolerance is therefore loose and on the mean.
  dat <- miscalibrated_scores()
  hal0 <- calibrated_probs(
    setup_MonotonicHAL(smoothness_orders = 0L, penalized = FALSE, seed = 2026L),
    dat
  )
  isotonic <- calibrated_probs(setup_Isotonic(), dat)
  expect_gt(cor(hal0, isotonic), 0.95)
  expect_lt(mean(abs(hal0 - isotonic)), 0.05)
})

## Degenerate inputs ----
test_that("MonotonicHAL calibration survives degenerate inputs", {
  skip_if_not_installed("hal9001")
  # None of these may hang or return NaN. They are the inputs a calibration
  # set can take when a resample is small or a fold is unlucky.
  fit_ok <- function(score, labels) {
    p <- tryCatch(
      calibrated_probs(
        setup_MonotonicHAL(seed = 2026L),
        list(score = score, labels = labels)
      ),
      error = function(e) NULL
    )
    # A refusal to fit is acceptable; silently returning NaN is not.
    is.null(p) || all(is.finite(p))
  }
  lv <- c("neg", "pos")

  # Tiny n.
  expect_true(fit_ok(
    c(0.1, 0.4, 0.6, 0.9),
    factor(c("neg", "neg", "pos", "pos"), levels = lv)
  ))

  # Perfectly separated scores.
  expect_true(fit_ok(
    c(0.01, 0.02, 0.03, 0.97, 0.98, 0.99),
    factor(c("neg", "neg", "neg", "pos", "pos", "pos"), levels = lv)
  ))

  # A calibration set containing a single class.
  set.seed(2026)
  expect_true(fit_ok(
    runif(40L),
    factor(rep("neg", 40L), levels = lv)
  ))
})


# calibrate() calibrator selection ----
### Three separate data sets ----
calibration_data <- function(n, seed) {
  set.seed(seed)
  x <- data.frame(a = rnorm(n), b = rnorm(n))
  p <- plogis(1.5 * x[["a"]] - x[["b"]])
  x[["y"]] <- factor(
    ifelse(runif(n) < p, "yes", "no"),
    levels = c("no", "yes")
  )
  x
}
dat_cal <- calibration_data(150L, seed = 2L)
dat_cal_test <- calibration_data(150L, seed = 3L)
mod_cal <- train(
  calibration_data(150L, seed = 1L),
  dat_test = dat_cal_test,
  hyperparameters = setup_GLM(),
  verbosity = 0L
)

## Default ----
test_that("the default calibrator depends on the task and the number of cases", {
  default <- function(type, n) default_calibrator(type, n)@algorithm
  expect_identical(default("Classification", 2L), "LogisticCalibration")
  expect_identical(default("Classification", 999L), "LogisticCalibration")
  expect_identical(default("Classification", 1000L), "Isotonic")
  expect_identical(default("Survival", 999L), "AFT")
  expect_identical(default("Survival", 1000L), "AFT")
})

test_that("calibrate() counts the calibration cases for its default", {
  dat <- calibration_data(1000L, seed = 4L)
  calibrator <- function(...) calibrate(mod_cal, ..., verbosity = 0L)@calibrator
  expect_identical(calibrator(calibration = dat), "Isotonic")
  expect_identical(calibrator(calibration = dat[-1L, ]), "LogisticCalibration")
  # The same limit for cases given as probabilities with their labels.
  prob <- predict(mod_cal, features(dat), verbosity = 0L)
  expect_identical(
    calibrator(predicted_probabilities = prob, true_labels = outcome(dat)),
    "Isotonic"
  )
  expect_identical(
    calibrator(
      predicted_probabilities = prob[-1L],
      true_labels = outcome(dat)[-1L]
    ),
    "LogisticCalibration"
  )
})

test_that("one default calibrates all models of a resampled classification", {
  # The test sets have 999, 1000, and 1000 cases: the smallest decides.
  resmod <- function(n) {
    train(
      calibration_data(n, seed = 5L),
      hyperparameters = setup_GLM(),
      outer_resampling_config = setup_KFold(n_resamples = 3L, seed = 1L),
      verbosity = 0L
    )
  }
  used <- function(cal) {
    unique(vapply(cal@calibration_models, function(m) m@algorithm, ""))
  }
  small <- resmod(2999L)
  sizes <- vapply(small@models, function(m) length(m@y_test), 1L)
  expect_true(min(sizes) < 1000L && max(sizes) >= 1000L)
  expect_identical(
    used(calibrate(small, verbosity = 0L)),
    "LogisticCalibration"
  )
  large <- resmod(3010L)
  expect_true(all(
    vapply(large@models, function(m) length(m@y_test), 1L) >= 1000L
  ))
  expect_identical(used(calibrate(large, verbosity = 0L)), "Isotonic")
})

test_that("calibrate() reports its default on Classification", {
  cal <- calibrate(
    mod_cal,
    calibration = dat_cal,
    verbosity = 0L
  )
  expect_s7_class(cal, CalibratedClassification)
  expect_identical(cal@calibrator, "LogisticCalibration")
  # The calibrator that ran is serialized, so a run is reproducible from its
  # output alone.
  expect_identical(to_json(cal)[["calibrator"]], "LogisticCalibration")
})

test_that("calibrate() reports its default on ClassificationRes", {
  resmod <- train(
    datc2,
    hyperparameters = setup_GLM(),
    outer_resampling_config = setup_KFold(n_resamples = 3L),
    verbosity = 0L
  )
  cal <- calibrate(
    resmod,
    resampler_config = setup_KFold(n_resamples = 3L),
    verbosity = 0L
  )
  expect_s7_class(cal, CalibratedClassificationRes)
  expect_identical(cal@calibrator, "LogisticCalibration")
  expect_identical(to_json(cal)[["calibrator"]], "LogisticCalibration")
})

## Resampled predictions ----
test_that("the calibrated predictions of a resampled model are its held-out cases", {
  resmod <- train(
    datc2,
    hyperparameters = setup_GLM(),
    outer_resampling_config = setup_KFold(n_resamples = 3L, seed = 1L),
    verbosity = 0L
  )
  cal <- calibrate(
    resmod,
    resampler_config = setup_KFold(n_resamples = 4L, seed = 1L),
    verbosity = 0L
  )
  test <- get_predictions(cal, "test", calibrated = TRUE)
  # Each case of an outer test set is held out by one calibration fit.
  expect_identical(nrow(test), nrow(datc2))
  expect_identical(table(test[["true"]]), table(outcome(datc2)))
  expect_false(anyNA(test))
  first <- cal@calibration_models[[1L]]
  rows <- test[test[["resample"]] == test[["resample"]][[1L]], ]
  expect_identical(
    rows[["true"]],
    unlist(unname(first@y_test))
  )
  expect_identical(
    rows[["predicted"]],
    unlist(unname(first@predicted_test))
  )
  expect_identical(
    rows[[grep("^prob_", names(rows))]],
    unlist(lapply(unname(first@predicted_prob_test), as.numeric))
  )
  # The confusion matrix counts the same predictions.
  metrics <- get_metrics(cal, "test", calibrated = TRUE)
  expect_identical(metrics@sample, "Calibrated Test")
  counts <- table(test[["true"]], test[["predicted"]])
  expect_equal(
    sort(as.numeric(as.matrix(metrics@confusion_matrix))),
    sort(as.numeric(counts))
  )

  training <- get_predictions(cal, "training", calibrated = TRUE)
  expect_identical(nrow(training), 3L * nrow(datc2))
  expect_identical(
    nrow(get_predictions(cal, calibrated = TRUE)),
    nrow(training) + nrow(test)
  )
})

## Explicit requests are honored ----
test_that("calibrate() honors an explicit MonotonicHAL request", {
  skip_if_not_installed("hal9001")
  # No substitution in either direction: the caller named an algorithm and the
  # object must report the one that ran.
  cal <- calibrate(
    mod_cal,
    calibration = dat_cal,
    hyperparameters = setup_MonotonicHAL(seed = 2026L),
    verbosity = 0L
  )
  expect_identical(cal@calibrator, "MonotonicHAL")
  expect_identical(to_json(cal)[["calibrator"]], "MonotonicHAL")
})

test_that("calibrate() propagates a calibration fit failure", {
  skip_if_not_installed("hal9001")
  # Calibration does not silently substitute a different algorithm when the
  # requested one fails.
  local_mocked_bindings(
    hal_fit = function(...) stop("synthetic backend failure")
  )
  expect_error(
    calibrate(
      mod_cal,
      calibration = dat_cal,
      hyperparameters = setup_MonotonicHAL(),
      verbosity = 0L
    ),
    "synthetic backend failure"
  )
})

test_that("calibrate() honors an explicit Isotonic request", {
  cal <- calibrate(
    mod_cal,
    calibration = dat_cal,
    hyperparameters = setup_Isotonic(),
    verbosity = 0L
  )
  expect_identical(cal@calibrator, "Isotonic")
})

## IFW guard ----
test_that("calibrate() rejects IFW on ClassificationRes", {
  skip_if_not_installed("hal9001")
  resmod <- train(
    datc2,
    hyperparameters = setup_GLM(),
    outer_resampling_config = setup_KFold(n_resamples = 3L),
    verbosity = 0L
  )
  expect_error(
    calibrate(
      resmod,
      hyperparameters = setup_MonotonicHAL(ifw = TRUE),
      verbosity = 0L
    ),
    "IFW"
  )
})


test_that("calibrate() rejects IFW on Classification", {
  expect_error(
    calibrate(
      mod_cal,
      setup_LightGBM(ifw = TRUE),
      calibration = dat_cal,
      verbosity = 0L
    ),
    "`ifw` must be FALSE",
    class = "rtemis_value_error"
  )
})


# calibrate() calibration cases ----
test_that("a data set and its probabilities with labels calibrate alike", {
  from_data <- calibrate(mod_cal, calibration = dat_cal, verbosity = 0L)
  prob <- predict(mod_cal, features(dat_cal))
  from_pair <- calibrate(
    mod_cal,
    predicted_probabilities = prob,
    true_labels = dat_cal[["y"]],
    verbosity = 0L
  )
  # The fit is the one of the calibrator on the two columns.
  by_hand <- train(
    data.table(
      predicted_probabilities = prob[, 1L],
      true_labels = dat_cal[["y"]]
    ),
    hyperparameters = setup_LogisticCalibration(),
    verbosity = 0L
  )
  expected <- predict(
    by_hand,
    data.frame(predicted_probabilities = mod_cal@predicted_prob_test[, 1L])
  )
  for (cal in list(from_data, from_pair)) {
    expect_identical(cal@predicted_prob_test_calibrated, expected)
    expect_identical(predict(cal, features(dat_cal_test)), expected)
    expect_identical(cal@n_calibration, 150L)
    expect_false(cal@calibrated_on_test)
  }
  # Vectors have no origin to record.
  expect_identical(
    from_data@calibration_fingerprint@hash,
    data_fingerprint(dat_cal)@hash
  )
  expect_null(from_pair@calibration_fingerprint)
  record <- to_json(from_data)
  expect_identical(record[["n_calibration"]], 150L)
  expect_false(record[["calibrated_on_test"]])
  expect_false(is.null(record[["calibration_fingerprint"]]))
  expect_match(
    repr(from_data, output_type = "plain"),
    "Calibrated using .* on 150 cases"
  )
})

test_that("calibrate() refuses calibration cases it cannot match to the model", {
  prob <- predict(mod_cal, features(dat_cal))[, 1L]
  y <- dat_cal[["y"]]
  refused <- function(pattern, ...) {
    expect_error(calibrate(mod_cal, ..., verbosity = 0L), pattern)
  }
  refused("received neither")
  refused(
    "received both forms",
    calibration = dat_cal,
    predicted_probabilities = prob,
    true_labels = y
  )
  refused("given together", predicted_probabilities = prob)
  refused("given together", true_labels = y)
  # Recycling and a reversed order of the classes would fit another map.
  refused(
    "one value for each case; received 50 and 150",
    predicted_probabilities = prob[1:50],
    true_labels = y
  )
  refused(
    "one value for each case; received 1 and 150",
    predicted_probabilities = 0.5,
    true_labels = y
  )
  reversed <- factor(y, levels = c("yes", "no"))
  refused(
    "must have the levels of the training outcome",
    predicted_probabilities = prob,
    true_labels = reversed
  )
  refused(
    "must have the levels of the training outcome",
    calibration = transform(dat_cal, y = reversed)
  )
  refused(
    "one-column matrix",
    predicted_probabilities = cbind(1 - prob, prob),
    true_labels = y
  )
  refused(
    "predicted_probabilities",
    predicted_probabilities = prob * 2,
    true_labels = y
  )
  refused("cases of both classes", calibration = dat_cal[y == "yes", ])
  incomplete <- dat_cal
  incomplete[["y"]][3L] <- NA
  refused("no missing values", calibration = incomplete)
  refused("Pass the calibration cases by name", dat_cal)
  refused("received `calibraton`", calibraton = dat_cal)
})

test_that("calibrate() refuses the training set", {
  expect_error(
    calibrate(
      mod_cal,
      calibration = calibration_data(150L, seed = 1L),
      verbosity = 0L
    ),
    "was not trained on"
  )
  expect_error(
    calibrate(
      mod_cal,
      predicted_probabilities = mod_cal@predicted_prob_training,
      true_labels = mod_cal@y_training,
      verbosity = 0L
    ),
    "was not trained on"
  )
})

test_that("calibrate() refuses models it has no valid result for", {
  cal <- calibrate(mod_cal, calibration = dat_cal, verbosity = 0L)
  expect_error(
    calibrate(cal, calibration = dat_cal, verbosity = 0L),
    "must be an uncalibrated model"
  )
  multiclass <- train(
    datc3_train,
    hyperparameters = setup_CART(),
    verbosity = 0L
  )
  expect_error(
    calibrate(multiclass, calibration = datc3_test, verbosity = 0L),
    "the outcome of `x` has 3 classes"
  )
  regression <- train(datr_train, hyperparameters = setup_GLM(), verbosity = 0L)
  expect_error(
    calibrate(regression, calibration = datr_test, verbosity = 0L),
    "supports .*, not regression"
  )
})

test_that("a calibrator fitted on the test set leaves it without calibrated results", {
  on_data <- calibrate(mod_cal, calibration = dat_cal_test, verbosity = 0L)
  on_pair <- calibrate(
    mod_cal,
    predicted_probabilities = mod_cal@predicted_prob_test,
    true_labels = mod_cal@y_test,
    verbosity = 0L
  )
  for (cal in list(on_data, on_pair)) {
    expect_true(cal@calibrated_on_test)
    expect_null(cal@metrics_test_calibrated)
    expect_null(cal@predicted_test_calibrated)
    expect_null(cal@predicted_prob_test_calibrated)
    # The uncalibrated results of the test set hold.
    expect_identical(get_metrics(cal, "test"), mod_cal@metrics_test)
    expect_error(
      get_metrics(cal, "test", calibrated = TRUE),
      "fitted on the test cases"
    )
    expect_error(
      get_predictions(cal, "test", calibrated = TRUE),
      "fitted on the test cases"
    )
    expect_s7_class(
      get_metrics(cal, "training", calibrated = TRUE),
      ClassificationMetrics
    )
    expect_identical(dim(predict(cal, features(dat_cal))), c(150L, 1L))
    expect_true(to_json(cal)[["calibrated_on_test"]])
    expect_match(
      repr(cal, output_type = "plain"),
      "Calibrated using .* on 150 test cases"
    )
  }
})

test_that("a resampled model has calibrated metrics of each outer resample", {
  resmod <- train(
    dat_cal,
    hyperparameters = setup_GLM(),
    outer_resampling_config = setup_KFold(n_resamples = 3L, seed = 1L),
    execution_config = setup_SerialExecution(),
    verbosity = 0L
  )
  expect_error(
    calibrate(resmod, calibration = dat_cal_test, verbosity = 0L),
    "must be NULL for a resampled model"
  )
  cal <- calibrate(
    resmod,
    resampler_config = setup_KFold(n_resamples = 4L, seed = 1L),
    verbosity = 0L
  )
  test <- get_metrics(cal, "test", calibrated = TRUE)
  expect_length(test@res_metrics, 3L)
  predictions <- get_predictions(cal, "test", calibrated = TRUE)
  for (i in seq_along(resmod@models)) {
    rows <- predictions[
      predictions[["resample"]] == unique(predictions[["resample"]])[[i]],
    ]
    # The cases that the uncalibrated metrics of the resample describe.
    expect_identical(nrow(rows), length(resmod@models[[i]]@y_test))
    expected <- classification_metrics(
      true_labels = rows[["true"]],
      predicted_labels = rows[["predicted"]],
      predicted_prob = rows[["prob_yes"]]
    )
    expect_equal(
      test@res_metrics[[i]]@metrics[["overall"]],
      expected@metrics[["overall"]]
    )
  }
  record <- to_json(cal)
  expect_false(is.null(record[["calibration_hyperparameters"]]))
  expect_false(is.null(record[["calibration_resampler"]]))
})


# available_calibration() ----
test_that("available_calibration() lists the monotonic calibrators", {
  algs <- available_calibration(verbosity = 0L)
  # The other available_* functions return a named character vector carrying
  # class "list" so `printls()` renders it; match that, not typeof().
  expect_identical(class(algs), "list")
  expect_named(algs, c("Isotonic", "LogisticCalibration", "MonotonicHAL"))
  # Descriptions are read from the supervised table, not restated, so they
  # cannot drift from what available_supervised() prints.
  supervised <- available_supervised(verbosity = 0L)
  expect_identical(algs[["Isotonic"]], supervised[["Isotonic"]])
  expect_identical(algs[["MonotonicHAL"]], supervised[["MonotonicHAL"]])
})

test_that("every calibration algorithm is a registered supervised algorithm", {
  # A name here that no setup_ function backs would abort inside calibrate().
  for (alg in names(available_calibration(verbosity = 0L))) {
    expect_s7_class(
      do.call(paste0("setup_", alg), list()),
      Hyperparameters
    )
  }
})

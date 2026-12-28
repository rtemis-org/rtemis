# test_SurvivalReview.R
# ::rtemis::
# 2026- EDG rtemis.org

# %% Fixtures ----
# Exponential times whose rate rises with x1; x2 is noise.
review_data <- function(n = 260L, seed = 2028L, unit = "months", effect = 1) {
  set.seed(seed)
  x1 <- rnorm(n)
  time <- rexp(n, rate = exp(effect * x1) / 10)
  censoring <- rexp(n, rate = 1 / 30)
  set_survival_outcome(
    data.frame(
      x1 = x1,
      x2 = rnorm(n),
      # Rounding creates tied times.
      time = ceiling(pmin(time, censoring)),
      event = time <= censoring
    ),
    time = "time",
    event = "event",
    time_unit = unit
  )
}

train_quiet <- function(...) {
  train(..., execution_config = setup_SerialExecution(), verbosity = 0L)
}

dat <- review_data()
dat_training <- dat[1:160, ]
dat_test <- dat[161:260, ]
mod <- train_quiet(
  dat_training,
  dat_test = dat_test,
  hyperparameters = setup_AFT()
)
rev <- review(mod)
res <- train_quiet(
  dat,
  hyperparameters = setup_AFT(),
  outer_resampling_config = setup_KFold(n = 4L, seed = 3L)
)
rev_res <- review(res)

row_of <- function(table, metric) {
  as.list(table[table[["metric"]] == metric, , drop = FALSE])
}
codes <- function(x) vapply(x@findings, function(f) f@code, character(1L))
finding <- function(x, code) x@findings[[match(code, codes(x))]]

value_of <- function(w, key) {
  w@values[["value"]][match(key, w@values[["key"]])]
}
section_text <- function(w, heading) {
  sections <- Filter(function(s) s@heading == heading, w@sections)
  paste(
    vapply(
      unlist(lapply(sections, function(s) s@paragraphs)),
      render_writeup_template,
      character(1L),
      values = w@values,
      ref_numbers = writeup_ref_numbers(w)
    ),
    collapse = " "
  )
}

# Case losses by the definition of Graf et al. (1999), one case and time at a
# time, with the censoring weights of `survfit()` on times where censorings
# follow the events.
case_losses <- function(y, survival, times, y_training) {
  time_training <- survival_time(y_training)
  censored <- 1 - survival_event(y_training)
  # A small shift puts each censoring after the events at the same time.
  fit <- survival::survfit(
    survival::Surv(time_training + 1e-6 * censored, censored) ~ 1
  )
  weight <- stats::stepfun(fit[["time"]], c(1, fit[["surv"]]))
  time <- survival_time(y)
  event <- survival_event(y)
  vapply(
    seq_along(time),
    function(i) {
      brier <- vapply(
        seq_along(times),
        function(j) {
          if (time[[i]] > times[[j]]) {
            (1 - survival[i, j])^2 / weight(times[[j]] + 1e-5)
          } else if (event[[i]] == 1) {
            survival[i, j]^2 / weight(time[[i]] - 1e-5)
          } else {
            0
          }
        },
        numeric(1L)
      )
      width <- diff(times)
      sum(width * (brier[-1L] + brier[-length(brier)]) / 2) / max(times)
    },
    numeric(1L)
  )
}


# %% Single split ----
test_that("the case losses are those of the definition", {
  y <- outcome(dat_test)
  y_training <- outcome(dat_training)
  predicted <- predict(mod, features(dat_test))
  losses <- review_survival_losses(y, predicted, y_training)
  expect_equal(
    losses[["loss"]],
    case_losses(y, predicted@survival, predicted@times, y_training)
  )
  expect_equal(
    mean(losses[["loss"]]),
    mod@metrics_test@metrics[["integrated_brier_score"]]
  )
  expect_identical(losses[["horizon"]], mod@metrics_test@horizon)
})

test_that("the integrated Brier score is compared with the training curve", {
  y <- outcome(dat_test)
  y_training <- outcome(dat_training)
  predicted <- predict(mod, features(dat_test))
  # The Kaplan-Meier curve of `survfit()`, given to every test case.
  curve <- summary(
    survival::survfit(
      survival::Surv(survival_time(y_training), survival_event(y_training)) ~ 1
    ),
    times = predicted@times
  )[["surv"]]
  baseline <- matrix(
    curve,
    nrow = nrow(dat_test),
    ncol = length(curve),
    byrow = TRUE
  )
  loss <- case_losses(y, predicted@survival, predicted@times, y_training)
  loss_baseline <- case_losses(y, baseline, predicted@times, y_training)
  test <- stats::t.test(loss_baseline, loss, paired = TRUE)
  row <- row_of(rev@baseline, "integrated_brier_score")
  expect_identical(row[["reference"]], "training_kaplan_meier")
  expect_identical(row[["method"]], "paired_t")
  expect_equal(row[["baseline"]], mean(loss_baseline))
  expect_equal(row[["difference"]], unname(test[["estimate"]]))
  expect_equal(
    c(row[["difference_lower"]], row[["difference_upper"]]),
    as.numeric(test[["conf.int"]])
  )
  expect_equal(row[["skill"]], 1 - mean(loss) / mean(loss_baseline))
  expect_identical(row[["outcome"]], "better")
  # The reported interval is that of the mean loss.
  performance <- row_of(rev@performance, "integrated_brier_score")
  expect_equal(
    c(performance[["lower"]], performance[["upper"]]),
    as.numeric(stats::t.test(loss)[["conf.int"]])
  )
})

test_that("concordance is compared with chance through its interval", {
  y <- outcome(dat_test)
  frame <- data.frame(
    time = survival_time(y),
    event = survival_event(y),
    protective = -mod@predicted_test@risk_score
  )
  reference <- survival::concordance(
    survival::Surv(time, event) ~ protective,
    data = frame
  )
  half <- stats::qnorm(0.975) * sqrt(reference[["var"]])
  row <- row_of(rev@baseline, "concordance")
  expect_equal(row[["model"]], unname(reference[["concordance"]]))
  expect_equal(
    c(row[["model_lower"]], row[["model_upper"]]),
    unname(reference[["concordance"]]) + c(-half, half)
  )
  expect_identical(row[["baseline"]], 0.5)
  expect_identical(row[["reference"]], "chance")
  expect_identical(row[["outcome"]], "better")
})

test_that("events and censored cases are counted", {
  events <- c(
    sum(survival_event(outcome(dat_training))),
    sum(survival_event(outcome(dat_test)))
  )
  expect_identical(rev@class_counts[["level"]], c("event", "censored"))
  expect_equal(
    rev@class_counts[["training"]],
    c(events[[1L]], 160 - events[[1L]])
  )
  expect_equal(rev@class_counts[["test"]], c(events[[2L]], 100 - events[[2L]]))
  expect_equal(rev@sample[["cases_per_predictor"]], events[[1L]] / 2)
  few <- review(mod, min_cases_per_predictor = 1000)
  expect_match(
    finding(few, "FEW_CASES_PER_PREDICTOR")@message,
    "training cases with the event per learner column.*proportional hazards"
  )
})

test_that("messages state the period the integrated Brier score covers", {
  expect_match(
    finding(rev, "BASELINE_INTEGRATED_BRIER")@message,
    paste0("up to ", format_time(mod@metrics_test@horizon), " months of"),
    fixed = TRUE
  )
  expect_match(finding(rev, "TEST_PRECISION")@message, "up to .* months is")
  expect_match(desc(mod), "was used for survival analysis.", fixed = TRUE)
  without_unit <- train_quiet(
    review_data(unit = NULL)[1:160, ],
    dat_test = review_data(unit = NULL)[161:260, ],
    hyperparameters = setup_AFT()
  )
  expect_match(
    finding(review(without_unit), "TEST_PRECISION")@message,
    "up to time [0-9]+ is"
  )
})

test_that("a survival review states what censoring leaves open", {
  expect_identical(
    rev@limitations,
    c(REVIEW_LIMITATIONS, REVIEW_LIMITATIONS_SURVIVAL)
  )
  expect_match(repr(rev, output_type = "plain"), "training Kaplan-Meier curve")
  expect_match(to_markdown(rev), "training cases with the event per")
})

test_that("a model without a test set is reviewed on its training cases", {
  x <- review(train_quiet(dat_training, hyperparameters = setup_AFT()))
  expect_null(x@baseline)
  expect_identical(codes(x)[[1L]], "NO_TEST_SET")
  expect_true(all(is.na(x@class_counts[["test"]])))
})

test_that("a test set without an event leaves concordance undefined", {
  censored <- dat_test[survival_event(outcome(dat_test)) == 0, ]
  x <- review(train_quiet(
    dat_training,
    dat_test = censored,
    hyperparameters = setup_AFT()
  ))
  expect_match(finding(x, "NO_TEST_EVENTS")@message, "concordance is undefined")
  row <- row_of(x@baseline, "concordance")
  expect_true(is.na(row[["model"]]))
  expect_true(is.na(row[["outcome"]]))
  expect_false("BASELINE_CONCORDANCE" %in% codes(x))
  expect_false(is.na(row_of(x@baseline, "integrated_brier_score")[["model"]]))
})

test_that("one test case gives no concordance and no interval", {
  one <- train_quiet(
    dat_training,
    dat_test = dat_test[1, ],
    hyperparameters = setup_AFT()
  )
  x <- review(one)
  expect_true(all(is.na(x@performance[["lower"]])))
  expect_true(is.na(row_of(x@performance, "concordance")[["test"]]))
  expect_false(
    is.na(row_of(x@performance, "integrated_brier_score")[["test"]])
  )
  w <- writeup(one)
  expect_match(
    section_text(w, "Comparison with a baseline"),
    "Test concordance could not be computed on these test cases."
  )
  expect_false(grepl(
    "Concordance was compared",
    section_text(w, "Performance measures and statistical analysis")
  ))
})

test_that("a training set with one event time has no integrated Brier score", {
  x <- dat_training
  y <- outcome(x)
  x[["survival"]] <- survival_outcome(
    ifelse(survival_event(y) == 1, 5, survival_time(y)),
    survival_event(y),
    time_unit = "months"
  )
  single_time <- train_quiet(
    x,
    dat_test = dat_test,
    hyperparameters = setup_AFT()
  )
  expect_null(single_time@metrics_test@horizon)
  w <- writeup(single_time)
  expect_match(section_text(w, "Model"), "at 1 time, a quantile of")
  expect_match(
    section_text(w, "Comparison with a baseline"),
    "Test integrated Brier score could not be computed"
  )
  methods <- section_text(w, "Performance measures and statistical analysis")
  expect_false(grepl("up to", methods))
  expect_false(grepl("Kaplan-Meier survival curve", methods))
})

test_that("a perfect ordering has no concordance interval", {
  y <- survival_outcome(1:6, rep(1, 6))
  fold <- list(
    y_test = y,
    predicted_test = SurvivalPrediction(
      risk_score = 6:1 + 0,
      median_time = rep(NA_real_, 6L),
      survival = matrix(0.5, 6L, 2L),
      times = c(1, 2)
    ),
    brier = list(loss = rep(0.1, 6L))
  )
  intervals <- review_survival_intervals(fold, 0.95)
  expect_identical(intervals[["concordance"]], c(1, NA, NA))
  # Equal losses have no spread, and missing ones no mean.
  expect_identical(intervals[["integrated_brier_score"]], c(0.1, NA, NA))
  fold[["brier"]][["loss"]] <- rep(NA_real_, 6L)
  expect_true(
    all(is.na(review_survival_intervals(fold, 0.95)[[
      "integrated_brier_score"
    ]]))
  )
})

test_that("the scale of XGBoost curves is suggested where it is not tuned", {
  skip_on_cran()
  skip_if_not_installed("xgboost")
  noise <- review_data(effect = 0)
  # Far too narrow a spread of times makes the curves worse than one curve.
  fit <- function(scale) {
    train_quiet(
      noise[1:160, ],
      dat_test = noise[161:260, ],
      hyperparameters = setup_XGBoost(
        force_nrounds = 10L,
        max_depth = 2L,
        aft_loss_distribution_scale = scale
      )
    )
  }
  x <- fit(0.1)
  comparison <- finding(review(x), "BASELINE_INTEGRATED_BRIER")
  expect_identical(comparison@severity, "warning")
  expect_match(comparison@suggestion, "aft_loss_distribution_scale")
  expect_null(review_scale_suggestion(fit(tune_over(0.5, 1))))
  expect_null(review_scale_suggestion(mod))
})


# %% Constant predictions ----
test_that("one curve for every case is reported as constant", {
  noise <- review_data(n = 120L, effect = 0)
  # A tree that may not split is a leaf.
  leaf <- setup_CART(minsplit = 1000L)
  single <- review(train_quiet(
    noise[1:80, ],
    dat_test = noise[81:120, ],
    hyperparameters = leaf
  ))
  expect_match(
    finding(single, "CONSTANT_PREDICTIONS")@message,
    "All test cases had the same predicted survival curve"
  )
  # A constant score orders no pair, so its concordance is chance.
  expect_identical(row_of(single@baseline, "concordance")[["model"]], 0.5)
  resampled <- review(train_quiet(
    noise,
    hyperparameters = leaf,
    outer_resampling_config = setup_KFold(n = 3L, seed = 1L)
  ))
  expect_match(
    finding(resampled, "CONSTANT_PREDICTIONS")@message,
    "In each resample, all test cases had the same predicted survival curve"
  )
  expect_false("CONSTANT_PREDICTIONS" %in% codes(rev))
  expect_false("CONSTANT_PREDICTIONS" %in% codes(rev_res))
})

test_that("a regression constant within each resample is reported", {
  x <- review(train_quiet(
    mtcars[, c("wt", "hp", "mpg")],
    hyperparameters = setup_CART(minsplit = 1000L),
    outer_resampling_config = setup_KFold(n = 3L, seed = 1L)
  ))
  expect_match(
    finding(x, "CONSTANT_PREDICTIONS")@message,
    "In each resample, all test cases had the same prediction"
  )
})


# %% Resampled ----
test_that("a resampled survival model is described without inference", {
  scores <- vapply(
    res@metrics_test@res_metrics,
    function(m) m@metrics[["integrated_brier_score"]],
    numeric(1L)
  )
  sizes <- lengths(res@y_test)
  performance <- row_of(rev_res@performance, "integrated_brier_score")
  expect_equal(performance[["test"]], mean(scores))
  expect_equal(performance[["test_sd"]], stats::sd(scores))
  # The mean over all cases weights each resample by its test cases.
  expect_equal(performance[["pooled"]], stats::weighted.mean(scores, sizes))
  expect_true(is.na(row_of(rev_res@performance, "concordance")[["pooled"]]))
  expect_true(all(is.na(rev_res@performance[["lower"]])))
  expect_true(all(is.na(rev_res@baseline[["outcome"]])))
  expect_identical(unique(rev_res@baseline[["method"]]), "descriptive")
  row <- row_of(rev_res@baseline, "integrated_brier_score")
  expect_equal(row[["difference"]], row[["baseline"]] - row[["model"]])
  expect_equal(row[["skill"]], 1 - row[["model"]] / row[["baseline"]])
  expect_identical(row[["resamples_compared"]], 4L)
})

test_that("every case of a k-fold run is counted once", {
  expect_identical(rev_res@sample[["n_test"]], 260L)
  expect_identical(rev_res@sample[["n_test_cases"]], 260L)
  expect_equal(
    rev_res@class_counts[["test"]],
    c(
      sum(survival_event(outcome(dat))),
      sum(survival_event(outcome(dat)) == 0)
    )
  )
})

test_that("resamples that end at different times are not pooled", {
  folds <- review_folds(res)
  expect_named(review_pooled_survival(folds), "integrated_brier_score")
  folds[[1L]][["brier"]][["horizon"]] <- 1
  expect_null(review_pooled_survival(folds))
  expect_identical(review_brier_label(folds), "integrated Brier score")
})

test_that("resamples without a test event are counted", {
  folds <- review_folds(res)
  y <- folds[[1L]][["y_test"]]
  folds[[1L]][["y_test"]] <- survival_outcome(
    survival_time(y),
    rep(0, length(y)),
    time_unit = "months"
  )
  x <- review_body(res, folds, level = 0.95, min_cases_per_predictor = 10)
  expect_match(
    finding(x, "NO_TEST_EVENTS")@message,
    "In 1 of 4 resamples, no test case had the event",
    fixed = TRUE
  )
})


# %% Writeup ----
test_that("the median follow-up is the reverse Kaplan-Meier median", {
  # Without tied times it is that of `survfit()` with the status reversed.
  set.seed(5)
  time <- rexp(80L)
  event <- rep(c(1, 0, 0, 1), 20L)
  reference <- summary(
    survival::survfit(survival::Surv(time, 1 - event) ~ 1)
  )[["table"]][["median"]]
  expect_equal(median_follow_up(survival_outcome(time, event)), reference)
  # Without censoring no follow-up was cut short.
  expect_identical(
    median_follow_up(survival_outcome(1:4, rep(1, 4))),
    NA_real_
  )
  # Events at a tied time are out of the risk set of its censorings: at 2, one
  # of two remaining cases is censored.
  expect_identical(
    median_follow_up(survival_outcome(c(1, 2, 2, 3), c(1, 1, 0, 1))),
    2
  )
})

test_that("the text states the events and the follow-up of each sample", {
  w <- writeup(mod)
  for (sample in c("training", "test")) {
    y <- outcome(if (sample == "training") dat_training else dat_test)
    expect_equal(value_of(w, paste0("events_", sample)), sum(survival_event(y)))
    expect_equal(
      value_of(w, paste0("event_percent_", sample)),
      mean(survival_event(y))
    )
    expect_equal(
      value_of(w, paste0("time_", sample, "_max")),
      max(survival_time(y))
    )
    expect_equal(
      value_of(w, paste0("median_follow_up_", sample)),
      median_follow_up(y)
    )
  }
  expect_match(
    section_text(w, "Data"),
    "right-censored time to an event, in months"
  )
  expect_match(
    section_text(w, "Performance measures and statistical analysis"),
    "infinitesimal jackknife"
  )
  expect_true(all(
    c("graf", "harrell", "kaplan_meier", "schemper", "survival") %in%
      w@references[["key"]]
  ))
  # Only a proportional hazards model has an Efron baseline hazard.
  expect_false("efron" %in% w@references[["key"]])
  expect_match(paste(w@not_reported, collapse = " "), "reasons for censoring")
})

test_that("a resampled model is described by its whole data", {
  w <- writeup(res)
  y <- outcome(dat)
  expect_equal(value_of(w, "cohort_all"), 260)
  expect_equal(value_of(w, "events_all"), sum(survival_event(y)))
  expect_match(section_text(w, "Evaluation"), "stratified by event and")
  expect_false(grepl("equal-width", section_text(w, "Evaluation")))
  boot <- train_quiet(
    dat,
    hyperparameters = setup_AFT(),
    outer_resampling_config = setup_Bootstrap(n = 2L, seed = 1L)
  )
  subsampled <- train_quiet(
    dat,
    hyperparameters = setup_AFT(),
    outer_resampling_config = setup_StratSub(n = 2L, seed = 1L)
  )
  cases <- function(y) sort(paste(survival_time(y), survival_event(y)))
  for (x in list(res, boot, subsampled)) {
    expect_identical(cases(writeup_cohorts(x, x@models)[["all"]]), cases(y))
  }
  # The baseline and the weights of a bootstrap resample count a repeated case
  # as often as the model saw it.
  fold <- review_folds(boot)[[1L]]
  expect_gt(length(fold[["y_training"]]), length(fold[["y_training_cases"]]))
  expect_equal(
    mean(fold[["brier"]][["loss"]]),
    boot@metrics_test@res_metrics[[1L]]@metrics[["integrated_brier_score"]]
  )
  times <- fold[["predicted_test"]]@times
  curve <- summary(
    survival::survfit(as_Surv(fold[["y_training"]]) ~ 1),
    times = times
  )[["surv"]]
  curves <- matrix(
    curve,
    nrow = length(fold[["y_test"]]),
    ncol = length(times),
    byrow = TRUE
  )
  expect_equal(
    fold[["brier"]][["loss_baseline"]],
    case_losses(fold[["y_test"]], curves, times, fold[["y_training"]])
  )
})

test_that("the text states the prediction times", {
  w <- writeup(mod)
  expect_equal(value_of(w, "n_times"), length(mod@predicted_test@times))
  expect_match(
    section_text(w, "Model"),
    paste0(
      "times, quantiles of the event times of the training cases up to the ",
      "last one with at least 10% of the cases at risk"
    )
  )
  expect_match(section_text(writeup(res), "Model"), "event times of the data")
  # Every event after nearly all cases are censored leaves the rule unmet.
  late <- dat_training
  late[["survival"]] <- survival_outcome(
    c(1:146, 200 + 1:14),
    rep(c(0, 1), c(146, 14))
  )
  late_mod <- train_quiet(late, hyperparameters = setup_AFT())
  expect_false(grepl("at risk", section_text(writeup(late_mod), "Model")))
})

test_that("a time with exactly a tenth of the cases at risk is in the grid", {
  y <- survival_outcome(c(1:54, rep(55, 6)), rep(1, 60))
  expect_identical(max(survival_grid(y)), 55)
})

test_that("resamples that end at different times state the range", {
  ctx <- writeup_context(res, rev_res)
  models <- ctx[["fits"]]
  models[[1L]]@metrics_test@horizon <- 7
  ctx[["fits"]] <- models
  w <- writeup_collector()
  text <- writeup_survival_measures(ctx, w)
  expect_match(
    text[[1L]],
    "up to the last time scored in a resample, between {horizon_min} and",
    fixed = TRUE
  )
  expect_identical(w[["values"]][["horizon_min"]][["value"]], 7)
})

test_that("times and follow-up are stated as recorded", {
  y <- survival_outcome(c(1022, 2, 3, 4), c(0, 1, 1, 1), time_unit = "days")
  events <- function(y) {
    ctx <- writeup_context(mod, rev)
    ctx[["cohorts"]] <- list(test = y)
    w <- writeup_collector()
    render_writeup_template(
      gsub(" \\{ref:schemper\\}", "", writeup_results_events(ctx, w)),
      writeup_values_table(w),
      integer()
    )
  }
  expect_match(events(y), "between 2 and 1,022 months.*was 1,022 months")
  expect_match(
    events(survival_outcome(c(1, 2.5), c(1, 1))),
    "between 1 and 2.5 months; without censored cases"
  )
  expect_match(
    events(survival_outcome(1:5, c(0, 1, 1, 1, 1))),
    "was not reached"
  )
})

test_that("a calibrated model is written up by its uncalibrated predictions", {
  half <- 161:210
  model <- train_quiet(
    dat_training,
    dat_test = dat[211:260, ],
    hyperparameters = setup_AFT()
  )
  calibrated <- calibrate(model, calibration = dat[half, ], verbosity = 0L)
  w <- writeup(calibrated)
  expect_match(
    paste(w@not_reported, collapse = " "),
    "The text describes the uncalibrated predictions"
  )
  expect_identical(w@review@performance, review(model)@performance)
  expect_false(any(grepl("calibrat", writeup(model)@not_reported)))
})

test_that("each algorithm's risk score and curve are described", {
  skip_on_cran()
  for (algorithm in c("CART", "GLMNET", "Ranger")) {
    skip_if_not_installed(c(
      CART = "rpart",
      GLMNET = "glmnet",
      Ranger = "ranger"
    )[[algorithm]])
    w <- writeup(train_quiet(
      dat_training,
      dat_test = dat_test,
      hyperparameters = switch(
        algorithm,
        CART = setup_CART(),
        GLMNET = setup_GLMNET(lambda = 0.01),
        Ranger = setup_Ranger(num_trees = 20L)
      )
    ))
    expect_match(
      section_text(w, "Model"),
      SURVIVAL_PARTS[[algorithm]][["risk_score"]],
      fixed = TRUE
    )
    expect_identical(
      "efron" %in% w@references[["key"]],
      algorithm != "Ranger"
    )
  }
})

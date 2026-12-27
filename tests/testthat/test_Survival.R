# test_Survival.R
# ::rtemis::
# 2026- EDG rtemis.org

# %% Fixtures ----
# Exponential times whose rate rises with x1 and falls with x2.
survival_data <- function(n = 200L, seed = 2026L, unit = "months", scale = 1) {
  set.seed(seed)
  x1 <- rnorm(n)
  x2 <- rnorm(n)
  g <- factor(sample(c("a", "b", "c"), n, replace = TRUE))
  time <- rexp(n, rate = exp(1.2 * x1 - 0.8 * x2) / 10)
  censoring <- rexp(n, rate = 1 / 30)
  set_survival_outcome(
    data.frame(
      x1 = x1,
      x2 = x2,
      g = g,
      # Rounding creates tied times.
      time = scale * ceiling(pmin(time, censoring)),
      event = time <= censoring
    ),
    time = "time",
    event = "event",
    time_unit = unit
  )
}

survival_hyperparameters <- function(algorithm) {
  switch(
    algorithm,
    GLMNET = setup_GLMNET(lambda = 0.01, alpha = 0),
    CART = setup_CART(),
    Ranger = setup_Ranger(num_trees = 50L),
    AFT = setup_AFT(),
    XGBoost = setup_XGBoost(force_nrounds = 20L, max_depth = 2L)
  )
}

survival_algorithms <- c("GLMNET", "CART", "Ranger", "AFT", "XGBoost")

test_that("every algorithm that supports survival is tested here", {
  traits <- .supervised_algorithms()
  supported <- traits[["name"]][traits[["survival"]]]
  expect_setequal(survival_algorithms, supported)
  expect_setequal(names(rtemis:::SURVIVAL_PARTS), supported)
})

skip_if_no_backend <- function(algorithm) {
  package <- switch(
    algorithm,
    GLMNET = "glmnet",
    CART = "rpart",
    Ranger = "ranger",
    AFT = "survival",
    XGBoost = "xgboost"
  )
  skip_if_not_installed(package)
}

train_survival <- function(
  x,
  algorithm,
  hyperparameters = survival_hyperparameters(algorithm),
  ...
) {
  train(
    x,
    hyperparameters = hyperparameters,
    execution_config = setup_SerialExecution(),
    verbosity = 0L,
    ...
  )
}

dat <- survival_data()
dat_train <- dat[1:140, ]
dat_test <- dat[141:200, ]

# %% Baseline hazard ----
test_that("the baseline hazard equals survfit() with Efron ties", {
  y <- outcome(dat)
  frame <- data.frame(
    time = survival_time(y),
    event = survival_event(y),
    x1 = dat[["x1"]]
  )
  weights <- rep(c(1, 2), length.out = nrow(frame))
  for (w in list(NULL, weights)) {
    frame[["w"]] <- w %||% rep(1, nrow(frame))
    fit <- survival::coxph(
      survival::Surv(time, event) ~ x1,
      data = frame,
      weights = w,
      ties = "efron"
    )
    lp <- frame[["x1"]] * stats::coef(fit)[[1L]]
    baseline <- rtemis:::baseline_hazard(y, lp, weights = w)
    at_mean <- data.frame(x1 = mean(frame[["x1"]]))
    reference <- summary(
      survival::survfit(fit, newdata = at_mean),
      times = baseline[["time"]]
    )
    expect_equal(
      baseline[["cumulative_hazard"]],
      as.numeric(reference[["cumhaz"]]),
      tolerance = 1e-8
    )
  }
})

test_that("the baseline hazard holds for widely spread scores", {
  # The risk sets of the last events are tiny beside the first.
  y <- outcome(dat)
  for (spread in c(1, 20, 60)) {
    lp <- spread * dat[["x1"]] / stats::sd(dat[["x1"]])
    baseline <- rtemis:::baseline_hazard(y, lp)
    risk <- exp(lp - mean(lp))
    time <- survival_time(y)
    event <- survival_event(y) == 1
    increments <- vapply(
      baseline[["time"]],
      function(at) {
        tied <- which(event & time == at)
        removed <- (seq_along(tied) - 1) / length(tied) * sum(risk[tied])
        sum(1 / (sum(risk[time >= at]) - removed))
      },
      numeric(1L)
    )
    expect_equal(
      baseline[["cumulative_hazard"]] / cumsum(increments),
      rep(1, length(increments)),
      tolerance = 1e-8
    )
  }
})

test_that("a case of weight 0 leaves the baseline hazard unchanged", {
  y <- outcome(dat)
  lp <- dat[["x1"]]
  kept <- seq_along(lp) > 5L
  # Scores of mean 0 in both, so that the two baselines are at one center.
  lp[!kept] <- 0
  lp[kept] <- lp[kept] - mean(lp[kept])
  expect_equal(
    rtemis:::baseline_hazard(y, lp, weights = as.numeric(kept)),
    rtemis:::baseline_hazard(y[kept], lp[kept])
  )
})

test_that("the median is the first time with survival at most one half", {
  survival <- rbind(c(0.9, 0.5, 0.2), c(0.9, 0.8, 0.7), c(0.4, 0.3, 0.1))
  expect_identical(
    rtemis:::curve_median(survival, c(2, 4, 6)),
    c(4, NA, 2)
  )
})

# %% Metrics ----
test_that("events precede censorings in the censoring distribution", {
  # At time 2 the event leaves first, so 4 cases are at risk of censoring.
  y <- survival_outcome(c(1, 2, 2, 3, 4, 5), c(1, 1, 0, 1, 1, 1))
  uncensored <- rtemis:::censoring_survival(y)
  expect_equal(uncensored(c(1, 2, 3)), c(1, 0.75, 0.75))
  expect_equal(uncensored(2, before = TRUE), 1)
})

test_that("the metrics agree with survival::brier() and concordance()", {
  # Distinct times: `brier()` counts a case censored exactly at a time as
  # observed there, where the definition of Graf et al. needs a later time.
  tied <- outcome(dat)
  y <- survival_outcome(
    survival_time(tied) + seq_along(tied) / 1000,
    survival_event(tied)
  )
  frame <- data.frame(
    time = survival_time(y),
    event = survival_event(y),
    x1 = dat[["x1"]],
    x2 = dat[["x2"]]
  )
  # `do.call()` stores the data in the fit's call, where `brier()` reads them.
  fit <- do.call(
    survival::coxph,
    list(
      survival::Surv(time, event) ~ x1 + x2,
      data = frame,
      x = TRUE,
      y = TRUE
    )
  )
  times <- rtemis:::survival_grid(y)
  curves <- summary(survival::survfit(fit, newdata = frame), times = times)
  predicted <- rtemis:::SurvivalPrediction(
    algorithm = "GLMNET",
    risk_score = unname(stats::predict(fit, type = "lp")),
    median_time = rep(NA_real_, nrow(frame)),
    survival = unname(t(curves[["surv"]])),
    times = times
  )
  metrics <- survival_metrics(y, predicted, true_training = y)
  brier <- survival::brier(fit, times = times)[["brier"]]
  expect_equal(
    metrics@metrics[["integrated_brier_score"]],
    sum(diff(times) * (brier[-1L] + brier[-length(brier)]) / 2) / max(times),
    tolerance = 1e-8
  )
  expect_equal(
    metrics@metrics[["concordance"]],
    unname(survival::concordance(fit)[["concordance"]]),
    tolerance = 1e-12
  )
})

test_that("a higher risk score for earlier events is a concordance of 1", {
  y <- survival_outcome(c(1, 2, 3, 4), c(1, 1, 1, 0))
  predicted <- function(risk) {
    rtemis:::SurvivalPrediction(
      algorithm = "GLMNET",
      risk_score = risk,
      median_time = c(1, 2, 3, 4),
      survival = matrix(0.5, 4L, 3L),
      times = c(1, 2, 3)
    )
  }
  concordance <- function(risk) {
    survival_metrics(y, predicted(risk), y)@metrics[["concordance"]]
  }
  expect_identical(concordance(c(4, 3, 2, 1)), 1)
  expect_identical(concordance(c(1, 2, 3, 4)), 0)
})

test_that("survival_metrics() checks its inputs", {
  y <- outcome(dat_test)
  model <- train_survival(dat_train, "CART")
  predicted <- predict(model, features(dat_test))
  expect_error(survival_metrics(1:60, predicted, y), "survival outcome")
  expect_error(
    survival_metrics(y[1:3], predicted, y),
    class = "rtemis_length_error"
  )
  expect_error(survival_metrics(y, 1:60, y))
})

# %% train() ----
for (algorithm in survival_algorithms) {
  test_that(paste("train() fits a survival", algorithm), {
    skip_if_no_backend(algorithm)
    model <- train_survival(dat_train, algorithm, dat_test = dat_test)
    expect_s7_class(model, rtemis:::Survival)
    expect_identical(model@type, "Survival")
    expect_gt(model@metrics_test@metrics[["concordance"]], 0.6)
    expect_lt(model@metrics_test@metrics[["integrated_brier_score"]], 0.25)

    predicted <- predict(model, features(dat_test))
    expect_equal(predicted@risk_score, model@predicted_test@risk_score)
    expect_equal(predicted@survival, model@predicted_test@survival)
    expect_identical(predicted@time_unit, "months")
    expect_true(all(apply(predicted@survival, 1L, diff) <= 1e-12))

    at <- predict(model, features(dat_test), times = c(2, 5))
    expect_identical(dim(at@survival), c(60L, 2L))
    expect_equal(at@risk_score, predicted@risk_score)
    expect_equal(at@median_time, predicted@median_time)

    # A higher risk score goes with lower survival.
    expect_lt(
      stats::cor(at@risk_score, at@survival[, 2L], method = "spearman"),
      -0.8
    )
    one <- predict(model, features(dat_test[1L, ]), times = 5)
    expect_equal(one@survival[[1L]], at@survival[1L, 2L])
    if (rtemis:::SURVIVAL_PARTS[[algorithm]][["extrapolates"]]) {
      expect_no_error(predict(model, features(dat_test), times = 1e6))
    } else {
      expect_error(
        predict(model, features(dat_test), times = 1e6),
        class = "rtemis_range_error"
      )
    }
    expect_error(
      predict(model, features(dat_test), times = c(5, 2)),
      "increasing order"
    )
    expect_output(print(model), "Survival")
    expect_type(describe(model), "character")
  })

  test_that(paste("a survival", algorithm, "follows the unit of time"), {
    skip_if_no_backend(algorithm)
    set.seed(1)
    months <- train_survival(survival_data(), algorithm)
    set.seed(1)
    scaled <- train_survival(
      survival_data(scale = 30, unit = "days"),
      algorithm
    )
    newdata <- features(dat_test)
    a <- predict(months, newdata)
    b <- predict(scaled, newdata)
    # XGBoost computes in single precision.
    single <- algorithm == "XGBoost"
    tolerance <- if (single) 1e-5 else testthat_tolerance()
    digits <- if (single) 4L else 8L
    expect_equal(b@times, a@times * 30)
    expect_equal(b@median_time, a@median_time * 30, tolerance = tolerance)
    expect_equal(b@survival, a@survival, tolerance = tolerance)
    expect_equal(
      rank(round(b@risk_score - mean(b@risk_score), digits)),
      rank(round(a@risk_score - mean(a@risk_score), digits))
    )
  })
}

for (algorithm in survival_algorithms) {
  test_that(paste("every table class trains the same", algorithm, "model"), {
    skip_if_not_installed("tibble")
    skip_if_no_backend(algorithm)
    models <- lapply(
      list(as.data.frame, data.table::as.data.table, tibble::as_tibble),
      function(make) {
        x <- make(dat_train)
        before <- data.table::copy(x)
        set.seed(1)
        model <- train_survival(x, algorithm, dat_test = make(dat_test))
        expect_identical(x, before)
        model
      }
    )
    for (model in models[-1L]) {
      expect_equal(
        model@predicted_test@survival,
        models[[1L]]@predicted_test@survival
      )
    }
  })
}

for (algorithm in survival_algorithms) {
  test_that(paste("case weights change a survival", algorithm, "fit"), {
    skip_if_no_backend(algorithm)
    weights <- ifelse(dat_train[["x1"]] > 0, 5, 1)
    set.seed(1)
    plain <- train_survival(dat_train, algorithm)
    set.seed(1)
    weighted <- train_survival(dat_train, algorithm, weights = weights)
    expect_false(isTRUE(all.equal(
      plain@predicted_training@survival,
      weighted@predicted_training@survival
    )))
  })
}

test_that("variable importance names the predictors", {
  skip_if_not_installed("glmnet")
  importance <- varimp_table(get_varimp(
    train_survival(dat_train, "GLMNET")
  ))
  expect_true(all(c("x1", "x2") %in% importance[["variable"]]))
})

# %% AFT ----
test_that("AFT predictions equal those of survreg() for every distribution", {
  newdata <- features(dat_test)
  for (distribution in rtemis:::AFT_DISTRIBUTIONS) {
    model <- train(
      dat_train,
      hyperparameters = setup_AFT(distribution = distribution),
      execution_config = setup_SerialExecution(),
      verbosity = 0L
    )
    predicted <- predict(model, newdata, times = c(2, 5, 1e4))
    backend <- model@model
    expect_equal(
      predicted@median_time,
      unname(stats::predict(backend, newdata, type = "quantile", p = 0.5)),
      tolerance = 1e-10
    )
    location <- unname(stats::predict(backend, newdata, type = "lp"))
    for (k in 1:2) {
      expect_equal(
        predicted@survival[, k],
        1 -
          survival::psurvreg(
            predicted@times[[k]],
            mean = location,
            scale = backend[["scale"]],
            distribution = distribution
          ),
        tolerance = 1e-10
      )
    }
    # Half of the cases are event-free at each case's own median.
    at_median <- predict(
      model,
      newdata[1L, ],
      times = predicted@median_time[[1L]]
    )
    expect_equal(at_median@survival[[1L]], 0.5, tolerance = 1e-10)
  }
})

test_that("AFT recovers a known effect on log time", {
  set.seed(2026)
  n <- 2000L
  x1 <- rnorm(n)
  time <- rweibull(n, shape = 2, scale = exp(1 + 0.5 * x1))
  censoring <- rexp(n, rate = 0.1)
  x <- set_survival_outcome(
    data.frame(x1, time = pmin(time, censoring), event = time <= censoring),
    "time",
    "event"
  )
  model <- train(
    x,
    hyperparameters = setup_AFT(),
    execution_config = setup_SerialExecution(),
    verbosity = 0L
  )
  expect_equal(
    unname(stats::coef(model@model)),
    c(1, 0.5),
    tolerance = 0.03
  )
  expect_equal(model@model[["scale"]], 0.5, tolerance = 0.05)
})

test_that("AFT predicts where a training set lacks a factor level", {
  x <- dat_train[dat_train[["g"]] != "c", ]
  expect_identical(nlevels(x[["g"]]), 3L)
  model <- train_survival(x, "AFT")
  expect_false(anyNA(predict(model, features(dat_test))@median_time))
})

# Two sets with few events where `survreg()` stops far from the maximum of the
# likelihood: the first with a warning, the second without one.
few_events <- function(warns) {
  if (warns) {
    set.seed(8)
    time <- sort(ceiling(rlnorm(40, 5, 1.5)))
    return(data.frame(
      time = time,
      event = seq_along(time) %in% c(30, 34, 37),
      x = rnorm(40)
    ))
  }
  # fmt: skip
  data.frame(
    time = c(
      44, 47, 55, 57, 63, 63, 64, 74, 76, 90, 91, 116, 124, 130, 131, 135, 136,
      138, 146, 152, 154, 159, 162, 174, 175, 197, 200, 200, 225, 229, 236, 249,
      253, 255, 281, 288, 322, 328, 332, 347
    ),
    event = seq_len(40L) %in% c(6L, 18L, 27L),
    x = c(
      -1.1, -0.7, -1.4, -0.4, -0.4, 0.3, -0.1, -0.1, -0.9, -1, -1.2, 1.9, -0.6,
      -2, -0.5, -1, 0.2, 0.8, 1.4, 0.1, 0.9, 0.2, -0.3, -0.8, -0.6, 1.1, -0.4,
      0.6, 1.2, 0, 0.3, -2.2, -0.3, 1.5, -0.6, -1.3, -0.8, -1.2, 0.2, 0.3
    )
  )
}

test_that("AFT reaches the maximum of the likelihood with few events", {
  for (warns in c(TRUE, FALSE)) {
    dat <- few_events(warns)
    fit <- function() {
      survival::survreg(survival::Surv(time, event) ~ x, data = dat)
    }
    if (warns) {
      expect_warning(direct <- fit(), "did not converge")
    } else {
      expect_no_warning(direct <- fit())
    }
    expect_no_warning(
      model <- train(
        set_survival_outcome(dat, time = "time", event = "event"),
        hyperparameters = setup_AFT(),
        verbosity = 0L
      )
    )
    expect_gt(abs(log(direct[["scale"]] / model@model[["scale"]])), 1)
    negative_log_likelihood <- function(p) {
      shape <- 1 / exp(p[3])
      scale <- exp(p[1] + p[2] * dat[["x"]])
      -sum(ifelse(
        dat[["event"]],
        dweibull(dat[["time"]], shape, scale, log = TRUE),
        pweibull(dat[["time"]], shape, scale, lower.tail = FALSE, log.p = TRUE)
      ))
    }
    optimum <- optim(
      c(log(max(dat[["time"]])), 0, 0),
      negative_log_likelihood,
      control = list(maxit = 5000L, reltol = 1e-12)
    )
    expect_equal(
      model@model[["loglik"]][[2L]],
      -optimum[["value"]],
      tolerance = 1e-6
    )
    expect_equal(
      c(coef(model@model), log(model@model[["scale"]])),
      optimum[["par"]],
      tolerance = 1e-3,
      ignore_attr = TRUE
    )
  }
})

test_that("the log-likelihood of an AFT model is that of survreg()", {
  dat <- as.data.frame(features(dat_train))
  dat[["y"]] <- as_Surv(outcome(dat_train))
  weights <- rep(c(1, 3), length.out = nrow(dat))
  for (distribution in AFT_DISTRIBUTIONS) {
    model <- survival::survreg(
      y ~ .,
      data = dat,
      weights = weights,
      dist = distribution
    )
    expect_equal(
      aft_log_likelihood(model, dat[["y"]], weights),
      model[["loglik"]][[2L]]
    )
  }
})

test_that("AFT keeps the case weights", {
  weights <- rep(c(1, 3), length.out = nrow(dat_train))
  model <- train(
    dat_train,
    weights = weights,
    hyperparameters = setup_AFT(),
    verbosity = 0L
  )
  dat <- as.data.frame(features(dat_train))
  dat[["y"]] <- as_Surv(outcome(dat_train))
  reference <- survival::survreg(y ~ ., data = dat, weights = weights)
  expect_equal(coef(model@model), coef(reference), ignore_attr = TRUE)
})

test_that("a GLMNET survival model finds the effect of a predictor far from 0", {
  skip_if_not_installed("glmnet")
  set.seed(1)
  n <- 400L
  year <- 1800 + runif(n, 0, 60)
  z <- rbinom(n, 1L, 0.4)
  time <- rexp(n, exp(0.03 * (year - 1830) + 0.7 * z) / 10)
  censoring <- rexp(n, 1 / 20)
  dat <- set_survival_outcome(
    data.frame(
      year = year,
      z = z,
      time = pmin(time, censoring),
      event = time <= censoring
    ),
    time = "time",
    event = "event"
  )
  model <- train(
    dat,
    hyperparameters = setup_GLMNET(lambda = 1e-5),
    verbosity = 0L
  )
  reference <- survival::coxph(as_Surv(outcome(dat)) ~ year + z)
  expect_equal(
    as.numeric(coef(model@model)),
    unname(coef(reference)),
    tolerance = 0.01
  )
})

test_that("a diverged GLMNET survival model raises an error", {
  solution <- list(lambda = 0.01, dev.ratio = 0.2)
  expect_no_error(check_cox_solution(solution))
  for (explained in c(-101, 434, NA)) {
    solution[["dev.ratio"]] <- explained
    expect_error(
      check_cox_solution(solution),
      "diverged at `lambda` = 0.01",
      class = "rtemis_runtime_error"
    )
  }
  # `cv.glmnet()` returns a path; the solution it predicts with is checked.
  chosen <- structure(
    list(
      lambda.1se = 0.1,
      glmnet.fit = list(lambda = c(0.2, 0.1, 0.05), dev.ratio = c(0, 0.1, -9))
    ),
    class = "cv.glmnet"
  )
  expect_no_error(check_cox_solution(chosen))
  chosen[["lambda.1se"]] <- 0.05
  expect_error(check_cox_solution(chosen), class = "rtemis_runtime_error")
})

test_that("AFT refuses an outcome that is not survival", {
  expect_error(
    train(iris, hyperparameters = setup_AFT(), verbosity = 0L),
    "set_survival_outcome",
    fixed = TRUE
  )
  expect_error(
    train(iris[1:4], hyperparameters = setup_AFT(), verbosity = 0L),
    "must be a survival outcome, not numeric"
  )
})

# %% Outcome named in a config ----
test_that("a config names the time and event columns of a survival outcome", {
  y <- "months"
  event <- "relapsed"
  raw <- data.frame(
    months = survival_time(outcome(dat_train)),
    relapsed = as.integer(survival_event(outcome(dat_train))),
    features(dat_train)
  )
  outcome_config <- setup_SurvivalOutcome(y, event, time_unit = "months")
  dir <- withr::local_tempdir()
  csv <- file.path(dir, "training.csv")
  data.table::fwrite(raw, csv)
  config <- setup_SuperConfig(
    dat_training_path = csv,
    outcome = outcome_config,
    character2factor = TRUE,
    hyperparameters = setup_AFT(),
    execution_config = setup_SerialExecution(),
    outdir = NULL,
    verbosity = 0L
  )

  # The document holds the object, and reads back as the same config.
  file <- file.path(dir, "config.json")
  write_config(config, file)
  written <- jsonlite::fromJSON(file, simplifyVector = FALSE)
  expect_identical(written[["outcome"]][["time"]], y)
  expect_identical(written[["outcome"]][["event"]], event)
  expect_identical(written[["outcome"]][["time_unit"]], "months")
  back <- read_config(file)
  expect_s7_class(back@outcome, rtemis:::SurvivalOutcomeConfig)
  expect_identical(back@outcome@time, y)

  # Nested in the printed config, the object is indented with its fields.
  printed <- repr(config, output_type = "plain")
  expect_match(printed, "\n +<SurvivalOutcomeConfig>\n")

  # From the file, from a document, and from memory, the fit is the same one.
  from_file <- train(back)
  from_memory <- train(setup_SuperConfigLive(
    dat_training = raw,
    outcome = outcome_config,
    hyperparameters = setup_AFT(),
    execution_config = setup_SerialExecution(),
    outdir = NULL,
    verbosity = 0L
  ))
  direct <- train_survival(
    set_survival_outcome(raw, y, event, time_unit = "months"),
    "AFT"
  )
  for (model in list(from_file, from_memory)) {
    expect_s7_class(model, rtemis:::Survival)
    expect_identical(record(model)[["outcome"]][["event"]], event)
    expect_identical(rtemis:::survival_time_unit(model@y_training), "months")
    expect_false(any(c(y, event) %in% model@xnames))
    expect_equal(
      stats::coef(model@model),
      stats::coef(direct@model),
      ignore_attr = TRUE
    )
  }
})

test_that("a survival outcome's columns have no second role", {
  raw <- data.frame(days = c(3, 5, 7), died = c(1L, 0L, 1L), a = 1:3)
  outcome_config <- setup_SurvivalOutcome("days", "died")
  expect_error(
    setup_SuperConfig(outcome = outcome_config, features = c("a", "days")),
    "superconfig.survival.features",
    fixed = TRUE
  )
  expect_error(
    setup_SuperConfigLive(raw, outcome = outcome_config, weights = "died"),
    "superconfig.survival.weights",
    fixed = TRUE
  )
  expect_error(
    setup_SuperConfig(outcome = outcome_config, positive_class = "1"),
    "superconfig.survival.positive-class",
    fixed = TRUE
  )
  expect_error(
    rtemis:::project_frame(raw, setup_SurvivalOutcome("day", "died")),
    "not in the data"
  )
  expect_error(
    rtemis:::.list_to_SurvivalOutcomeConfig(list(time = "days")),
    "missing: `event`"
  )
  # A value without a key would take the argument of its position.
  expect_error(
    rtemis:::.list_to_SurvivalOutcomeConfig(
      list(time = "days", event = "died", "months")
    ),
    "must have a key"
  )
})

# %% XGBoost ----
test_that("XGBoost survival probabilities follow the time distribution", {
  skip_if_not_installed("xgboost")
  newdata <- features(dat_test)
  for (distribution in c("normal", "logistic", "extreme")) {
    model <- train(
      dat_train,
      hyperparameters = setup_XGBoost(
        force_nrounds = 10L,
        max_depth = 2L,
        aft_loss_distribution = distribution,
        aft_loss_distribution_scale = 0.7
      ),
      execution_config = setup_SerialExecution(),
      verbosity = 0L
    )
    predicted <- predict(model, newdata, times = c(1, 3, 100))
    # The booster's own prediction is the exponential of the location.
    location <- -predicted@risk_score
    transformed <- rtemis:::apply_preprocessor(
      model@preprocessor_internal,
      newdata,
      verbosity = 0L
    )
    own <- predict(
      model@model,
      xgboost::xgb.DMatrix(
        as.matrix(transformed),
        feature_types = xgboost::getinfo(model@model, "feature_type"),
        nthread = 1L
      )
    )
    expect_equal(exp(location), as.numeric(own), tolerance = 1e-5)
    for (k in seq_along(predicted@times)) {
      expected <- 1 -
        survival::psurvreg(
          predicted@times[[k]],
          mean = location,
          scale = 0.7,
          distribution = switch(
            distribution,
            normal = "lognormal",
            logistic = "loglogistic",
            extreme = "weibull"
          )
        )
      expect_lt(max(abs(predicted@survival[, k] - expected)), 1e-10)
    }
    at_median <- predict(
      model,
      newdata[1L, ],
      times = predicted@median_time[[1L]]
    )
    expect_equal(at_median@survival[[1L]], 0.5, tolerance = 1e-10)
  }
})

test_that("tuning XGBoost on survival carries nrounds to the final fit", {
  skip_if_not_installed("xgboost")
  model <- train(
    dat_train,
    hyperparameters = setup_XGBoost(
      max_nrounds = 60L,
      max_depth = 2L,
      aft_loss_distribution_scale = tune_over(0.5, 1)
    ),
    tuner_config = setup_GridSearch(setup_KFold(3L, seed = 1L)),
    execution_config = setup_SerialExecution(),
    verbosity = 0L
  )
  grid <- model@tuner@tuning_results[["param_grid"]]
  expect_type(grid[["nrounds"]], "integer")
  expect_identical(
    xgboost::xgb.get.num.boosted.rounds(model@model),
    model@hyperparameters[["nrounds"]]
  )
  expect_true(
    model@hyperparameters[["aft_loss_distribution_scale"]] %in% c(0.5, 1)
  )
})

# %% Resampling and tuning ----
test_that("every fold and grid cell shares the run's time grid", {
  model <- train_survival(
    dat_train,
    "CART",
    outer_resampling_config = setup_KFold(3L, seed = 1L)
  )
  expect_s7_class(model, rtemis:::SurvivalRes)
  grids <- lapply(model@models, function(m) m@predicted_test@times)
  expect_identical(grids[[1L]], rtemis:::survival_grid(outcome(dat_train)))
  for (grid in grids[-1L]) {
    expect_identical(grid, grids[[1L]])
  }

  # Tuning cells read the grid from the outcome column, which each inner
  # resample is a subset of.
  column <- outcome(rtemis:::with_survival_grid(dat_train))
  expect_identical(attr(column[1:50], "times"), grids[[1L]])
  tuned <- train_survival(
    dat_train,
    "CART",
    hyperparameters = setup_CART(maxdepth = tune_over(1L, 3L)),
    tuner_config = setup_GridSearch(setup_KFold(2L, seed = 1L))
  )
  expect_identical(tuned@predicted_training@times, grids[[1L]])
})

test_that("predictions of a resampled survival model average the curves", {
  model <- train_survival(
    dat_train,
    "CART",
    outer_resampling_config = setup_KFold(3L, seed = 1L)
  )
  newdata <- features(dat_test)
  average <- predict(model, newdata, times = c(2, 5))
  parts <- lapply(model@models, predict, newdata, times = c(2, 5))
  expect_equal(
    average@survival,
    Reduce(`+`, lapply(parts, function(p) p@survival)) / 3
  )
  expect_identical(average@n_models, 3L)
  # The times requested set where survival is read, and nothing else.
  at_run_times <- predict(model, newdata)
  expect_identical(average@risk_score, at_run_times@risk_score)
  expect_identical(average@median_time, at_run_times@median_time)
  expect_identical(average@times, c(2, 5))
  expect_gt(length(unique(at_run_times@risk_score)), 1L)
  expect_length(predict(model, newdata, type = "all"), 3L)
  expect_output(print(model), "Concordance|concordance")
  expect_match(
    desc(model),
    "The mean integrated Brier score was .* on the test set, and the mean concordance index was .* on the test set across 3"
  )
})

test_that("survival models are described and ranked by the Brier score, with the concordance beside it", {
  dat <- survival_data()
  models <- lapply(list(good = c("x1", "x2"), poor = "g"), function(keep) {
    columns <- c(keep, "survival")
    train(
      dat[1:140, columns],
      dat_test = dat[141:200, columns],
      hyperparameters = setup_AFT(),
      verbosity = 0L
    )
  })
  metrics <- lapply(models, function(m) m@metrics_test@metrics)
  brier <- vapply(metrics, function(m) m[["integrated_brier_score"]], 0)
  concordance <- vapply(metrics, function(m) m[["concordance"]], 0)
  expect_named(metrics[[1L]], c("integrated_brier_score", "concordance"))
  text <- desc(models[["good"]])
  expect_match(
    text,
    paste("and", ddSci(brier[["good"]]), "on the test set, and the"),
    fixed = TRUE
  )
  expect_match(
    text,
    paste("and", ddSci(concordance[["good"]]), "on the test set."),
    fixed = TRUE
  )
  # A lower score ranks first, whatever the order in the list.
  expect_lt(brier[["good"]], brier[["poor"]])
  text <- desc(models[c("poor", "good")], output_type = "plain")
  expect_match(text, "The top-performing model was good", fixed = TRUE)
  expect_match(
    text,
    paste0(
      "In the same order, their test-set concordance was ",
      ddSci(concordance[["good"]], decimal_places = 3L),
      " and ",
      ddSci(concordance[["poor"]], decimal_places = 3L)
    ),
    fixed = TRUE
  )
})

test_that("tuning a survival model minimizes the integrated Brier score", {
  model <- train(
    dat_train,
    hyperparameters = setup_CART(cp = tune_over(0.001, 0.9)),
    tuner_config = setup_GridSearch(setup_KFold(3L, seed = 1L)),
    execution_config = setup_SerialExecution(),
    verbosity = 0L
  )
  # A complexity of 0.9 prunes to the root, which ranks no case.
  expect_identical(model@hyperparameters[["cp"]], 0.001)
})

# %% Calibration ----
dat_calibration <- survival_data(120L, seed = 11L)

test_that("calibrate() fits an AFT model on the risk scores of new cases", {
  model <- train_survival(dat_train, "CART", dat_test = dat_test)
  cal <- calibrate(model, calibration = dat_calibration, verbosity = 0L)
  expect_s7_class(cal, CalibratedSurvival)
  expect_identical(cal@calibrator, "AFT")
  expect_identical(cal@n_calibration, 120L)
  # The event rate that CART predicts enters as its logarithm, and the
  # calibrated curves are at the times of the model.
  table <- data.table::data.table(
    risk_score = log(predict(model, features(dat_calibration))@risk_score),
    survival = outcome(dat_calibration)
  )
  attr(table[["survival"]], "times") <- model@predicted_training@times
  by_hand <- train_survival(table, "AFT")
  expected <- predict(
    by_hand,
    data.frame(risk_score = log(model@predicted_test@risk_score))
  )
  expect_equal(cal@predicted_test_calibrated, expected)
  expect_equal(predict(cal, features(dat_test)), expected)
  expect_identical(expected@times, model@predicted_test@times)
  expect_equal(
    get_metrics(cal, "test", calibrated = TRUE)@metrics,
    survival_metrics(outcome(dat_test), expected, outcome(dat_train))@metrics
  )
  record <- to_json(cal)
  expect_identical(record[["calibrator"]], "AFT")
  expect_identical(record[["n_calibration"]], 120L)
  text <- repr(cal, output_type = "plain")
  expect_match(text, "on 120 cases")
  expect_match(text, "Pre => Post Calibration")
})

test_that("calibration improves survival predictions that ignore the shape of time", {
  # The scale of the time distribution is set far from the one of the data.
  skip_if_not_installed("xgboost")
  model <- train_survival(
    survival_data(400L, seed = 21L),
    "XGBoost",
    hyperparameters = setup_XGBoost(
      force_nrounds = 20L,
      max_depth = 2L,
      aft_loss_distribution_scale = 5
    ),
    dat_test = survival_data(400L, seed = 22L)
  )
  cal <- calibrate(
    model,
    calibration = survival_data(400L, seed = 23L),
    verbosity = 0L
  )
  brier <- function(calibrated) {
    get_metrics(cal, "test", calibrated)@metrics[["integrated_brier_score"]]
  }
  expect_lt(brier(TRUE), brier(FALSE))
})

test_that("calibrate() refuses survival cases it cannot fit on", {
  model <- train_survival(dat_train, "CART", dat_test = dat_test)
  refused <- function(pattern, ...) {
    expect_error(calibrate(model, ..., verbosity = 0L), pattern)
  }
  refused("none was given")
  refused("was not trained on", calibration = dat_train)
  refused(
    "received `true_labels`",
    calibration = dat_calibration,
    true_labels = 1
  )
  censored <- dat_calibration[
    survival_event(outcome(dat_calibration)) == 0,
  ]
  refused("at least one event", calibration = censored)
  refused(
    "days",
    calibration = survival_data(120L, seed = 11L, unit = "days")
  )
  cal <- calibrate(model, calibration = dat_test, verbosity = 0L)
  expect_true(cal@calibrated_on_test)
  expect_null(cal@predicted_test_calibrated)
  expect_error(
    get_metrics(cal, "test", calibrated = TRUE),
    "fitted on the test cases"
  )
  expect_error(
    calibrate(cal, calibration = dat_calibration, verbosity = 0L),
    "must be an uncalibrated model"
  )
})

test_that("a resampled survival model is calibrated in each resample", {
  model <- train_survival(
    dat_train,
    "CART",
    outer_resampling_config = setup_KFold(n_resamples = 3L, seed = 1L)
  )
  cal <- calibrate(
    model,
    resampler_config = setup_KFold(n_resamples = 3L, seed = 1L),
    verbosity = 0L
  )
  expect_s7_class(cal, CalibratedSurvivalRes)
  test <- get_metrics(cal, "test", calibrated = TRUE)
  expect_length(test@res_metrics, 3L)
  expect_identical(
    sum(lengths(lapply(cal@predicted_test_calibrated, \(p) p@risk_score))),
    nrow(dat_train)
  )
  # Each resample's curves are scored against the outcomes in the same order.
  for (i in seq_along(model@models)) {
    folds <- cal@calibration_models[[i]]
    expect_equal(
      test@res_metrics[[i]]@metrics,
      survival_metrics(
        survival_outcome(
          unlist(lapply(unname(folds@y_test), survival_time)),
          unlist(lapply(unname(folds@y_test), survival_event)),
          time_unit = "months"
        ),
        cal@predicted_test_calibrated[[i]],
        model@models[[i]]@y_training
      )@metrics
    )
  }
  predicted <- predict(cal, features(dat_test))
  expect_identical(predicted@n_models, 3L)
  expect_identical(nrow(predicted@survival), nrow(dat_test))
  expect_match(repr(cal, output_type = "plain"), "Pre => Post")
  expect_identical(
    get_predictions(cal, "test", calibrated = TRUE)[, .N],
    nrow(dat_train)
  )
})

for (algorithm in survival_algorithms) {
  test_that(paste("calibrate() takes a", algorithm, "survival model"), {
    skip_on_cran()
    skip_if_no_backend(algorithm)
    model <- train_survival(dat_train, algorithm, dat_test = dat_test)
    cal <- calibrate(model, calibration = dat_calibration, verbosity = 0L)
    predicted <- predict(cal, features(dat_test), times = c(2, 5))
    expect_identical(dim(predicted@survival), c(nrow(dat_test), 2L))
    expect_false(anyNA(predicted@survival))
  })
}


# %% Refusals ----
test_that("unsupported survival runs name what is supported", {
  expect_error(
    train(
      dat_train,
      hyperparameters = setup_LightCART(),
      execution_config = setup_SerialExecution(),
      verbosity = 0L
    ),
    "Algorithms that support survival"
  )
  expect_error(
    train_survival(
      dat_train,
      "CART",
      outer_resampling_config = setup_LOOCV()
    ),
    "more than one case"
  )
  model <- train_survival(dat_train, "CART", dat_test = dat_test)
  for (refused in list(
    \() review(model),
    \() writeup(model),
    \() explain(model, features(dat_test)),
    \() conformal(model, dat_test)
  )) {
    expect_error(refused(), "supports .*, not survival")
  }
  expect_error(
    bias_variance(
      dat_train,
      hyperparameters = setup_CART(),
      dat_test = dat_test,
      verbosity = 0L
    ),
    "not survival"
  )
  expect_error(
    train_survival(
      dat_train,
      "SuperLearner",
      hyperparameters = setup_SuperLearner(
        list(CART = setup_CART(), Ranger = setup_Ranger())
      )
    ),
    "Algorithms that support survival"
  )
})

test_that("a survival forest refuses missing predictors", {
  skip_if_not_installed("ranger")
  x <- dat_train
  x[["x1"]][[3L]] <- NA
  expect_error(train_survival(x, "Ranger"), "missing")
})

test_that("the integrated Brier score equals its definition on tied times", {
  # Graf et al. (1999), written out per case and time, with the censoring
  # distribution of `survfit()` on times where censorings follow the events.
  y <- survival_outcome(
    c(1, 1, 2, 2, 2, 3, 3, 4, 5, 5, 6, 6),
    c(1, 0, 1, 1, 0, 0, 1, 1, 0, 1, 1, 0)
  )
  time <- survival_time(y)
  event <- survival_event(y)
  later <- time + ifelse(event == 0, 1e-6, 0)
  censoring <- survival::survfit(survival::Surv(later, 1 - event) ~ 1)
  uncensored <- function(t) {
    summary(censoring, times = t, extend = TRUE)[["surv"]]
  }
  times <- c(1, 2, 3, 4, 5)
  survival <- outer(seq_along(time), times, function(i, t) {
    exp(-t * (0.1 + i / 60))
  })
  score <- vapply(
    seq_along(times),
    function(k) {
      mean(vapply(
        seq_along(time),
        function(i) {
          if (time[[i]] <= times[[k]] && event[[i]] == 1) {
            survival[i, k]^2 / uncensored(time[[i]] - 1e-9)
          } else if (time[[i]] > times[[k]]) {
            (1 - survival[i, k])^2 / uncensored(times[[k]] + 1e-3)
          } else {
            0
          }
        },
        numeric(1L)
      ))
    },
    numeric(1L)
  )
  predicted <- rtemis:::SurvivalPrediction(
    algorithm = "AFT",
    risk_score = rep(0, length(y)),
    median_time = rep(NA_real_, length(y)),
    survival = survival,
    times = times
  )
  metrics <- survival_metrics(y, predicted, true_training = y)
  expect_equal(
    metrics[["integrated_brier_score"]],
    sum(diff(times) * (score[-1L] + score[-5L]) / 2) / 5,
    tolerance = 1e-10
  )
  # Equal scores order no pair.
  expect_identical(metrics[["concordance"]], 0.5)

  days <- survival_outcome(time, event, "days")
  months <- survival_outcome(time, event, "months")
  expect_error(survival_metrics(days, predicted, days), "same time unit")
  predicted@time_unit <- "days"
  expect_error(survival_metrics(days, predicted, months), "same time unit")
})

test_that("an algorithm's messages name a call that works", {
  skip_if_not_installed("ranger")
  incomplete <- dat_train
  incomplete[["x1"]][[1L]] <- NA
  expect_error(
    train_survival(incomplete, "Ranger"),
    "setup_SupervisedPreprocessor(impute = TRUE)",
    fixed = TRUE
  )
  model <- train_survival(
    incomplete,
    "Ranger",
    preprocessor_config = setup_SupervisedPreprocessor(impute = TRUE)
  )
  expect_s7_class(model, rtemis:::Survival)
})

test_that("a GLMNET family that does not fit the outcome stops before tuning", {
  skip_if_not_installed("glmnet")
  expect_error(
    train_survival(
      dat_train,
      "GLMNET",
      hyperparameters = setup_GLMNET(
        family = "binomial",
        alpha = tune_over(0, 1)
      )
    ),
    "^`family` must be"
  )
})

test_that("an AFT model names a level it was not trained on", {
  x <- data.frame(
    group = factor(rep(c("a", "b"), 20L)),
    survival = survival_outcome(1:40 / 4, rep(c(1, 1, 0, 1), 10L))
  )
  model <- train_survival(x, "AFT")
  expect_error(
    predict(model, data.frame(group = factor("c"))),
    "`group` must hold levels of the training set (a, b); received c",
    fixed = TRUE
  )
  expect_false(
    "(Intercept)" %in%
      varimp_table(get_varimp(model))[["variable"]]
  )
})

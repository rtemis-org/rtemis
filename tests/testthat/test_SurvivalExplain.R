# test_SurvivalExplain.R
# ::rtemis::
# 2026- EDG rtemis.org

# `explain()` of survival models. The contributions and the baseline sum to the
# `risk_score` that `predict()` returns for the same object, and the kernel
# estimates equal Shapley values enumerated here from `predict()` alone.

# %% Fixtures ----
# The rate of the event rises with x1 and with level "c" of g, and falls with x2.
explain_data <- function(n = 160L, seed = 2029L) {
  set.seed(seed)
  x1 <- rnorm(n)
  x2 <- rnorm(n)
  g <- factor(sample(c("a", "b", "c"), n, replace = TRUE))
  time <- rexp(n, rate = exp(1.2 * x1 - 0.8 * x2 + (g == "c")) / 10)
  censoring <- rexp(n, rate = 1 / 30)
  set_survival_outcome(
    data.frame(
      x1 = x1,
      x2 = x2,
      g = g,
      time = ceiling(pmin(time, censoring)),
      event = time <= censoring
    ),
    time = "time",
    event = "event",
    time_unit = "months"
  )
}

learners <- list(
  AFT = setup_AFT(),
  CART = setup_CART(),
  GLMNET = setup_GLMNET(lambda = 0.01, alpha = 0),
  Ranger = setup_Ranger(num_trees = 20L),
  XGBoost = setup_XGBoost(force_nrounds = 10L, max_depth = 2L)
)
backends <- c(
  AFT = "survival",
  CART = "rpart",
  GLMNET = "glmnet",
  Ranger = "ranger",
  XGBoost = "xgboost"
)

train_quiet <- function(...) {
  train(..., execution_config = setup_SerialExecution(), verbosity = 0L)
}

# A model of one algorithm, fitted on first use.
fits <- new.env()
fit_of <- function(algorithm) {
  skip_if_not_installed(backends[[algorithm]])
  if (is.null(fits[[algorithm]])) {
    set.seed(11L)
    fits[[algorithm]] <- train_quiet(
      dat,
      hyperparameters = learners[[algorithm]]
    )
  }
  fits[[algorithm]]
}

dat <- explain_data()
newdata <- features(dat)[1:6, ]
background <- features(dat)[101:130, ]

# TreeSHAP takes no background; every other estimator needs one.
explain_quiet <- function(x, algorithm = x@algorithm, ...) {
  tree <- explanation_traits(algorithm)[["estimator"]] == "TreeSHAP"
  explain(
    x,
    newdata,
    background = if (!tree) background,
    verbosity = 0L,
    ...
  )
}
kernel <- setup_SHAP(estimator = "kernel", seed = 5L)

total <- function(x) {
  unname(rowSums(x@phi[["risk_score"]]) + x@baseline[, "risk_score"])
}

# Interventional Shapley values by their definition: the value of a set of
# predictors is the mean prediction with these from the case and the others from
# each background case.
enumerated_shapley <- function(predict_risk, newdata, background) {
  p <- ncol(newdata)
  sets <- as.matrix(expand.grid(rep(list(c(FALSE, TRUE)), p)))
  phi <- matrix(0, nrow(newdata), p, dimnames = list(NULL, names(newdata)))
  for (i in seq_len(nrow(newdata))) {
    value <- apply(sets, 1L, function(known) {
      mixed <- background
      for (j in which(known)) {
        mixed[[j]] <- rep(newdata[[j]][i], nrow(background))
      }
      mean(predict_risk(mixed))
    })
    for (j in seq_len(p)) {
      for (s in which(!sets[, j])) {
        with_j <- sets[s, ]
        with_j[[j]] <- TRUE
        size <- sum(sets[s, ])
        weight <- factorial(size) * factorial(p - size - 1L) / factorial(p)
        joined <- which(colSums(t(sets) == with_j) == p)
        phi[i, j] <- phi[i, j] + weight * (value[[joined]] - value[[s]])
      }
    }
  }
  phi
}


# %% One model ----
for (algorithm in names(learners)) {
  test_that(paste(algorithm, "contributions sum to the risk score"), {
    if (algorithm == "Ranger") {
      skip_if_not_installed("shapr")
    }
    mod <- fit_of(algorithm)
    x <- explain_quiet(mod)
    risk <- predict(mod, newdata, verbosity = 0L)@risk_score
    expect_equal(total(x), risk, tolerance = 1e-6)
    expect_equal(as.numeric(x@predicted), risk, tolerance = 1e-6)
    expect_named(x@phi, "risk_score")
    expect_identical(x@feature_names, names(newdata))
    expect_identical(x@space, "input")
    expect_identical(x@scale, "margin")
    traits <- explanation_traits(algorithm)
    expect_identical(x@estimator, traits[["estimator"]])
    expect_identical(x@exact, traits[["exact"]])
  })

  test_that(paste(algorithm, "contributions raise the risk with x1"), {
    if (algorithm == "Ranger") {
      skip_if_not_installed("shapr")
    }
    phi <- explain_quiet(fit_of(algorithm))@phi[["risk_score"]]
    expect_gt(cor(phi[, "x1"], newdata[["x1"]], method = "spearman"), 0)
    if (algorithm %in% c("AFT", "GLMNET")) {
      expect_lt(cor(phi[, "x2"], newdata[["x2"]]), -0.999)
    }
  })

  test_that(paste("the kernel estimate for", algorithm, "is enumerated"), {
    skip_on_cran()
    skip_if_not_installed("shapr")
    mod <- fit_of(algorithm)
    x <- explain(
      mod,
      newdata,
      background = background,
      config = kernel,
      verbosity = 0L
    )
    predict_risk <- function(cases) {
      predict(mod, cases, verbosity = 0L)@risk_score
    }
    expect_equal(
      unname(x@phi[["risk_score"]]),
      unname(enumerated_shapley(predict_risk, newdata, background)),
      tolerance = 1e-5
    )
    expect_equal(x@baseline[[1L]], mean(predict_risk(background)))
  })
}

test_that("the LinearSHAP of AFT and GLMNET equals the enumeration", {
  for (algorithm in c("AFT", "GLMNET")) {
    mod <- fit_of(algorithm)
    x <- explain_quiet(mod)
    predict_risk <- function(cases) {
      predict(mod, cases, verbosity = 0L)@risk_score
    }
    expect_equal(
      unname(x@phi[["risk_score"]]),
      unname(enumerated_shapley(predict_risk, newdata, background)),
      tolerance = 1e-6,
      info = algorithm
    )
    expect_equal(
      x@baseline[[1L]],
      mean(predict_risk(background)),
      info = algorithm
    )
  }
})

test_that("the baseline of a survival tree is its mean training rate", {
  mod <- fit_of("CART")
  x <- explain_quiet(mod)
  # Case weights are 1, so the coverage of the leaves is their number of cases.
  expect_equal(
    x@baseline[[1L]],
    mean(mod@predicted_training@risk_score),
    tolerance = 1e-8
  )
})

test_that("case weights enter the baseline of a tree and the risk score", {
  w <- seq(0.2, 3, length.out = nrow(dat))
  for (algorithm in c("AFT", "CART", "GLMNET", "XGBoost")) {
    skip_if_not_installed(backends[[algorithm]])
    mod <- train_quiet(
      dat,
      hyperparameters = learners[[algorithm]],
      weights = w
    )
    x <- explain_quiet(mod)
    expect_equal(
      total(x),
      predict(mod, newdata, verbosity = 0L)@risk_score,
      tolerance = 1e-6,
      info = algorithm
    )
    if (algorithm == "CART") {
      rate <- mod@predicted_training@risk_score
      expect_equal(x@baseline[[1L]], sum(w * rate) / sum(w), tolerance = 1e-8)
      expect_gt(abs(x@baseline[[1L]] - mean(rate)), 1e-4)
    }
  }
})

test_that("a tree without a split has no contributions", {
  skip_if_not_installed("rpart")
  mod <- train_quiet(dat, hyperparameters = setup_CART(cp = 1))
  expect_identical(nrow(mod@model[["frame"]]), 1L)
  x <- explain_quiet(mod)
  expect_true(all(x@phi[["risk_score"]] == 0))
  expect_equal(total(x), predict(mod, newdata, verbosity = 0L)@risk_score)
})

test_that("every distribution of AFT and a tuned penalty are explained", {
  skip_if_not_installed("glmnet")
  configs <- c(
    lapply(
      c("exponential", "lognormal", "loglogistic"),
      function(distribution) setup_AFT(distribution = distribution)
    ),
    list(setup_GLMNET(alpha = 1))
  )
  for (config in configs) {
    set.seed(13L)
    mod <- train_quiet(dat, hyperparameters = config)
    expect_equal(
      total(explain_quiet(mod)),
      predict(mod, newdata, verbosity = 0L)@risk_score,
      tolerance = 1e-6
    )
  }
})

test_that("one predictor carries the whole deviation", {
  skip_if_not_installed("survival")
  one <- dat[, setdiff(names(dat), c("x2", "g"))]
  mod <- train_quiet(one, hyperparameters = learners[["AFT"]])
  res <- train_quiet(
    one,
    hyperparameters = learners[["AFT"]],
    outer_resampling_config = setup_StratSub(n_resamples = 2L, seed = 3L)
  )
  for (fit in list(mod, res)) {
    x <- explain(
      fit,
      newdata["x1"],
      background = background["x1"],
      config = kernel,
      verbosity = 0L
    )
    expect_true(x@exact)
    expect_equal(total(x), predict(fit, newdata["x1"])@risk_score)
  }
})

test_that("a tree of one split gives its predictor the whole deviation", {
  skip_if_not_installed("rpart")
  mod <- train_quiet(dat, hyperparameters = setup_CART(maxdepth = 1L))
  x <- explain_quiet(mod)
  used <- as.character(mod@model[["frame"]][["var"]][[1L]])
  expect_equal(
    unname(x@phi[["risk_score"]][, used]),
    as.numeric(x@predicted - x@baseline)
  )
  expect_true(all(
    x@phi[["risk_score"]][, setdiff(names(newdata), used)] == 0
  ))
})


# %% Preprocessing and factors ----
test_that("the preprocessing of the model is applied to both samples", {
  skip_if_not_installed("glmnet")
  mod <- train_quiet(
    dat,
    hyperparameters = learners[["GLMNET"]],
    preprocessor_config = setup_SupervisedPreprocessor(
      scale = TRUE,
      center = TRUE,
      one_hot = TRUE
    )
  )
  x <- explain_quiet(mod)
  expect_equal(total(x), predict(mod, newdata, verbosity = 0L)@risk_score)
  expect_identical(x@space, "input")
})

test_that("an AFT model without cases of a level is explained", {
  skip_if_not_installed("survival")
  mod <- train_quiet(
    dat[dat[["g"]] != "c", ],
    hyperparameters = learners[["AFT"]]
  )
  known <- features(dat)[dat[["g"]] != "c", ]
  x <- explain(mod, known[1:4, ], background = known, verbosity = 0L)
  expect_equal(
    total(x),
    predict(mod, known[1:4, ], verbosity = 0L)@risk_score
  )
})

test_that("a level absent from training is named", {
  unseen <- newdata
  unseen[["g"]] <- factor("d")
  for (algorithm in c("AFT", "GLMNET")) {
    mod <- fit_of(algorithm)
    for (samples in list(
      list(unseen, background),
      list(newdata, unseen)
    )) {
      expect_error(
        explain(mod, samples[[1L]], samples[[2L]], verbosity = 0L),
        "`g` must hold levels of the training set",
        class = "rtemis_value_error"
      )
    }
  }
})


# %% Resampled models ----
# Few models and predictors keep the enumeration short.
resampled <- function(hyperparameters, n) {
  set.seed(12L)
  train_quiet(
    dat,
    hyperparameters = hyperparameters,
    outer_resampling_config = setup_StratSub(n = n, seed = 3L)
  )
}

test_that("the average explains the averaged risk score", {
  skip_on_cran()
  skip_if_not_installed("shapr")
  for (algorithm in names(learners)) {
    skip_if_not_installed(backends[[algorithm]])
    res <- resampled(learners[[algorithm]], n = 2L)
    x <- explain(res, newdata, background = background, verbosity = 0L)
    averaged <- predict(res, newdata)
    expect_equal(total(x), averaged@risk_score, info = algorithm)
    expect_identical(x@estimator, "KernelSHAP")
    expect_false(x@exact)
    expect_equal(
      unname(x@phi[["risk_score"]]),
      unname(enumerated_shapley(
        function(cases) predict(res, cases)@risk_score,
        newdata,
        background
      )),
      tolerance = 1e-5,
      info = algorithm
    )
    # Each resample is explained on its own risk score, by its own estimator.
    each <- explain_quiet(res, type = "all")
    expect_named(each, names(res@models))
    for (i in seq_along(each)) {
      expect_equal(
        total(each[[i]]),
        predict(res@models[[i]], newdata, verbosity = 0L)@risk_score,
        tolerance = 1e-6,
        info = algorithm
      )
      expect_identical(
        each[[i]]@exact,
        explanation_traits(algorithm)[["exact"]]
      )
    }
  }
})

test_that("one resample is explained as its model", {
  skip_if_not_installed("survival")
  res <- resampled(learners[["AFT"]], n = 1L)
  x <- explain_quiet(res)
  expect_equal(total(x), predict(res, newdata)@risk_score)
  expect_identical(x@estimator, "LinearSHAP")
  exact <- explain_quiet(res, config = setup_SHAP(estimator = "exact"))
  expect_equal(exact@phi, x@phi)
})

test_that("an average has no exact estimator and needs a background", {
  skip_if_not_installed("rpart")
  res <- resampled(learners[["CART"]], n = 2L)
  expect_error(
    explain(
      res,
      newdata,
      background = background,
      config = setup_SHAP(estimator = "exact"),
      verbosity = 0L
    ),
    "`estimator` must be \"auto\" or \"kernel\"",
    class = "rtemis_unsupported_error"
  )
  expect_error(
    explain(res, newdata, verbosity = 0L),
    "background",
    class = "rtemis_missing_error"
  )
  expect_error(
    explain(res, newdata, background, config = list(), verbosity = 0L),
    class = "rtemis_type_error"
  )
})


# %% Calibrated models ----
test_that("a calibrated model is explained before calibration", {
  mod <- fit_of("AFT")
  cal <- calibrate(mod, calibration = explain_data(80L, 31L), verbosity = 0L)
  expect_equal(explain_quiet(cal)@phi, explain_quiet(mod)@phi)
  expect_message(
    explain(cal, newdata, background = background),
    "before calibration"
  )
})

test_that("the average of a calibrated model is that of the model", {
  skip_on_cran()
  skip_if_not_installed("shapr")
  res <- resampled(learners[["AFT"]], n = 2L)
  cal <- calibrate(res, verbosity = 0L)
  x <- explain(cal, newdata, background = background, verbosity = 0L)
  expect_equal(total(x), predict(res, newdata)@risk_score)
})


# %% Refusals and readers ----
test_that("a survival model has no probability scale", {
  mod <- fit_of("AFT")
  for (estimator in c("auto", "kernel")) {
    expect_error(
      explain(
        mod,
        newdata,
        background = background,
        config = setup_SHAP(estimator = estimator, scale = "probability"),
        verbosity = 0L
      ),
      "`scale` must be \"margin\"",
      class = "rtemis_value_error"
    )
  }
})

test_that("the readers of an explanation name the risk score", {
  x <- explain_quiet(fit_of("AFT"))
  importance <- get_varimp(x)
  expect_named(importance@measures, "risk_score")
  one <- shap_case(x, newdata, case = 2L)
  expect_identical(one[["class"]], "risk_score")
  expect_equal(
    one[["baseline"]] + sum(one[["steps"]][["contribution"]]),
    one[["predicted"]]
  )
  expect_identical(nrow(shap_long(x, newdata)), 18L)
  expect_identical(unique(shap_by_level(x, newdata)[["feature"]]), "g")
  expect_identical(to_json(x)[["classes"]], "risk_score")
})

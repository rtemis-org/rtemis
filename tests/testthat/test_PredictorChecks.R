# test_PredictorChecks.R
# ::rtemis::
# 2026- EDG rtemis.org

# New data matches the training data in the names, order, and type of its
# predictors, and a factor is read by its labels.

set.seed(2026)
n <- 150L
dat <- data.frame(
  a = rnorm(n),
  b = runif(n),
  g = factor(sample(c("x", "y", "z"), n, TRUE), levels = c("x", "y", "z"))
)
dat[["y"]] <- dat[["a"]] + 2 * (dat[["g"]] == "y") + rnorm(n, 0, 0.3)
survival_dat <- dat
survival_dat[["y"]] <- survival_outcome(
  rexp(n, exp(dat[["a"]])),
  rbinom(n, 1, 0.7)
)
new <- features(dat)[1:8, ]

fit <- function(hyperparameters, x = dat, ...) {
  train(
    x,
    hyperparameters = hyperparameters,
    execution_config = setup_SerialExecution(),
    verbosity = 0L,
    ...
  )
}
# The part of a prediction that states a value for each case.
values <- function(model, newdata) {
  predicted <- predict(model, newdata, verbosity = 0L)
  if (S7_inherits(predicted, rtemis:::SurvivalPrediction)) {
    predicted@risk_score
  } else {
    predicted
  }
}
glmnet_config <- function() setup_GLMNET(lambda = 0.01)


test_that("predictor types separate numbers, factors, and other columns", {
  x <- data.frame(i = 1:2, d = c(0.5, 1), f = factor(1:2), t = c("a", "b"))
  x[["o"]] <- factor(1:2, ordered = TRUE)
  x[["l"]] <- c(TRUE, FALSE)
  # The class alone: `bit64` stores its integers in the bits of a double.
  x[["b"]] <- structure(c(5e-324, 1e-323), class = "integer64")
  types <- c(
    i = "numeric",
    d = "numeric",
    f = "factor",
    t = "character",
    o = "factor",
    l = "logical",
    b = "integer64"
  )
  expect_identical(rtemis:::predictor_types(x), types)
  expect_identical(
    rtemis:::predictor_types(data.table::as.data.table(x)),
    types
  )
  expect_error(
    rtemis:::check_numeric_or_factor(x),
    "3 predictors are neither numeric nor a factor.*`b` \\(integer64\\)"
  )
})


test_that("prediction refuses a predictor of another type", {
  skip_on_cran()
  for (algorithm in list(
    setup_GLM(),
    glmnet_config(),
    setup_CART(),
    setup_Ranger(num_trees = 10L),
    setup_LightRF(nrounds = 5L)
  )) {
    model <- fit(algorithm)
    label <- model@algorithm
    expect_identical(
      model@predictor_types,
      c(a = "numeric", b = "numeric", g = "factor")
    )
    number_as_text <- transform(new, a = as.character(a))
    expect_error(
      values(model, number_as_text),
      "`a` must be numeric, not character",
      class = "rtemis_type_error",
      info = label
    )
    labels_as_text <- transform(new, g = as.character(g))
    expect_error(
      values(model, labels_as_text),
      "`g` must be a factor, not character",
      info = label
    )
    # `as.numeric()` alone returns the codes of a factor.
    expect_error(
      values(model, transform(new, a = factor(a))),
      "`a` must be numeric, not factor.*as.numeric\\(as.character\\(x\\)\\)",
      info = label
    )
    # A column of whole numbers is numeric.
    whole <- transform(new, b = 1L)
    expect_equal(
      values(model, whole),
      values(model, transform(whole, b = 1)),
      info = label
    )
  }
})


test_that("the types are those of the data before preprocessing", {
  skip_on_cran()
  model <- fit(
    glmnet_config(),
    preprocessor_config = setup_SupervisedPreprocessor(one_hot = TRUE)
  )
  expect_identical(model@predictor_types[["g"]], "factor")
  expect_false("g" %in% model@xnames)
  expect_length(values(model, new), nrow(new))
  expect_error(
    values(model, transform(new, g = as.character(g))),
    "`g` must be a factor"
  )
})


test_that("a model without recorded types predicts", {
  model <- fit(setup_GLM())
  expected <- values(model, new)
  model@predictor_types <- NULL
  expect_identical(values(model, new), expected)
})


test_that("each data set of a run has the predictors of the training set", {
  training <- dat[1:100, ]
  test <- dat[101:150, ]
  for (argument in c("dat_validation", "dat_test")) {
    run <- function(value) {
      do.call(
        fit,
        c(
          list(glmnet_config(), training),
          stats::setNames(list(value), argument)
        )
      )
    }
    expect_error(
      run(test[, c("b", "a", "g", "y")]),
      paste0("names and order in `", argument, "`")
    )
    expect_error(
      run(transform(test, a = as.character(a))),
      paste0("of `", argument, "` must have its type")
    )
  }
})


test_that("GLMNET reads a factor by its labels", {
  relabel <- function(x, ...) {
    transform(x, g = factor(as.character(g), ...))
  }
  classes <- dat
  classes[["y"]] <- cut(dat[["y"]], 3L, labels = c("low", "mid", "high"))
  binary <- dat
  binary[["y"]] <- factor(ifelse(dat[["y"]] > 0.5, "yes", "no"))
  for (x in list(dat, binary, classes, survival_dat)) {
    for (hyperparameters in list(glmnet_config(), setup_GLMNET())) {
      model <- fit(hyperparameters, x)
      expected <- values(model, new)
      # The same cases in the training sample.
      expect_equal(
        unname(as.matrix(expected)),
        unname(as.matrix(
          if (model@type == "Classification") {
            model@predicted_prob_training[1:8, ]
          } else if (model@type == "Survival") {
            model@predicted_training@risk_score[1:8]
          } else {
            model@predicted_training[1:8]
          }
        ))
      )
      expect_equal(
        values(model, relabel(new, levels = c("z", "y", "x"))),
        expected
      )
      expect_equal(
        values(model, relabel(new, levels = c("x", "y", "z"), ordered = TRUE)),
        expected
      )
      # Only the levels present, as in a small file.
      two <- new[new[["g"]] != "x", ]
      expect_equal(
        unname(as.matrix(values(model, relabel(two)))),
        unname(as.matrix(expected)[new[["g"]] != "x", , drop = FALSE])
      )
      unknown <- new
      levels(unknown[["g"]])[[1L]] <- "q"
      expect_error(
        values(model, unknown),
        "must hold levels of the training set"
      )
    }
  }
})


test_that("Ranger and BART report cases with unseen levels", {
  skip_if_not_installed("ranger")
  unknown <- new
  levels(unknown[["g"]])[[1L]] <- "q"
  n_unseen <- sum(unknown[["g"]] == "q")
  reported <- paste0("Feature 'g': .* ", n_unseen, " cases? with unseen levels")
  models <- list(
    fit(setup_Ranger(num_trees = 10L)),
    fit(setup_Ranger(num_trees = 10L), survival_dat)
  )
  if (requireNamespace("stochtree", quietly = TRUE)) {
    models <- c(
      models,
      list(fit(setup_BART(num_gfr = 2L, num_burnin = 0L, num_mcmc = 5L)))
    )
  }
  for (model in models) {
    expect_message(predict(model, unknown, verbosity = 1L), reported)
    expect_no_message(predict(model, unknown, verbosity = 0L))
    expect_no_message(predict(model, new, verbosity = 1L))
  }
})


test_that("GLMNET predictions equal those of a design built by hand", {
  design <- function(x) {
    cbind(
      a = x[["a"]],
      b = x[["b"]],
      gy = as.numeric(x[["g"]] == "y"),
      gz = as.numeric(x[["g"]] == "z")
    )
  }
  reference <- glmnet::glmnet(design(dat), dat[["y"]], lambda = 0.01)
  reordered <- transform(
    new,
    g = factor(as.character(g), levels = c("z", "y", "x"))
  )
  expect_equal(
    unname(values(fit(glmnet_config()), reordered)),
    unname(predict(reference, design(new))[, 1L])
  )
})


test_that("LinearSHAP of GLMNET uses the factor coding of the training data", {
  model <- fit(glmnet_config())
  reordered <- transform(
    new,
    g = factor(as.character(g), levels = c("z", "y", "x"))
  )
  phi <- function(newdata) {
    explain(
      model,
      newdata,
      background = features(dat),
      verbosity = 0L
    )@phi
  }
  expect_equal(phi(reordered), phi(new))
})


test_that("an incomplete case keeps its place or is refused", {
  skip_on_cran()
  # One missing number, and one missing label, which one-hot encoding codes as
  # zeros.
  incomplete <- list(a = new, g = new)
  incomplete[["a"]][["a"]][[2L]] <- NA
  incomplete[["g"]][["g"]][[2L]] <- NA
  for (model in list(fit(glmnet_config()), fit(setup_GLM()))) {
    for (x in incomplete) {
      expect_equal(
        unname(values(model, x)),
        unname(replace(values(model, new), 2L, NA)),
        info = model@algorithm
      )
    }
  }
  for (model in list(
    fit(setup_LinearSVM()),
    fit(setup_RadialSVM()),
    fit(setup_KNN()),
    fit(setup_MARS()),
    fit(setup_SPLS()),
    fit(glmnet_config(), survival_dat),
    fit(setup_AFT(), survival_dat),
    fit(setup_Ranger(num_trees = 10L), survival_dat)
  )) {
    for (nm in names(incomplete)) {
      expect_error(
        values(model, incomplete[[nm]]),
        paste0(
          "in `newdata` must have no missing values .*`",
          nm,
          "` has some"
        ),
        class = "rtemis_missing_data",
        info = model@algorithm
      )
    }
  }
  # Algorithms that take missing values in training predict each case.
  for (model in list(fit(setup_CART()), fit(setup_CART(), survival_dat))) {
    for (x in incomplete) {
      expect_false(anyNA(values(model, x)))
    }
  }
  model <- fit(
    setup_KNN(),
    preprocessor_config = setup_SupervisedPreprocessor(impute = TRUE)
  )
  for (x in incomplete) {
    expect_length(values(model, x), nrow(new))
    expect_false(anyNA(values(model, x)))
  }
})


test_that("an algorithm that takes no missing value scores complete sets", {
  training <- dat[1:100, ]
  test <- dat[101:150, ]
  test[["g"]][[3L]] <- NA
  for (argument in c("dat_validation", "dat_test")) {
    data <- stats::setNames(list(test), argument)
    run <- function(...) do.call(fit, c(list(...), data))
    expect_error(
      run(setup_GLM(), training),
      paste0("in `", argument, "` must have no missing values for GLM; `g` has")
    )
    expect_no_error(run(setup_CART(), training))
    expect_no_error(run(
      setup_GLM(),
      training,
      preprocessor_config = setup_SupervisedPreprocessor(impute = TRUE)
    ))
  }
})


test_that("a refusal names the argument that holds the data", {
  skip_on_cran()
  model <- fit(glmnet_config())
  other <- transform(dat, a = as.character(a))
  expect_error(
    explain(model, new, background = features(other), verbosity = 0L),
    "Each predictor of `background`"
  )
  expect_error(
    conformal(model, new, calibration = other, verbosity = 0L),
    "Each predictor of `calibration`"
  )
  expect_error(
    values(model, new[, c("b", "a", "g")]),
    "in another order. Expected: a, b, g"
  )
})


test_that("an incomplete extra set is refused before tuning", {
  dat <- data.frame(a = c(1:60) / 10, b = rep(c(0, 1, 3), 20L))
  dat[["y"]] <- dat[["a"]] + dat[["b"]]
  incomplete <- dat[1:10, ]
  incomplete[["a"]][[2L]] <- NA
  testthat::local_mocked_bindings(tune = function(...) stop("tuning ran"))
  fit <- function(...) {
    train(
      dat,
      hyperparameters = setup_GLMNET(alpha = 1, lambda = tune_over(0.1, 0.2)),
      tuner_config = setup_GridSearch(),
      verbosity = 0L,
      ...
    )
  }
  expect_error(fit(), "tuning ran")
  expect_error(
    fit(dat_test = incomplete),
    "`dat_test`",
    class = "rtemis_missing_data"
  )
  expect_error(
    fit(dat_validation = incomplete),
    "`dat_validation`",
    class = "rtemis_missing_data"
  )
  # Imputation completes the set, so the search runs.
  expect_error(
    fit(
      dat_test = incomplete,
      preprocessor_config = setup_SupervisedPreprocessor(impute = TRUE)
    ),
    "tuning ran"
  )
})


test_that("conformal(), explain(), and bias_variance() need complete cases", {
  set.seed(2026)
  dat <- data.frame(a = rnorm(120), b = rnorm(120))
  dat[["y"]] <- dat[["a"]] + rnorm(120, sd = 0.2)
  complete <- dat[81:120, ]
  incomplete <- complete
  incomplete[["b"]][[3L]] <- NA
  model <- train(dat[1:80, ], hyperparameters = setup_GLM(), verbosity = 0L)
  expect_identical(
    unname(which(is.na(predict(model, features(incomplete))))),
    3L
  )
  refused <- function(code, where) {
    expect_error(code, where, fixed = TRUE, class = "rtemis_missing_data")
  }
  bound <- function(newdata, calibration, x = model) {
    conformal(
      x,
      features(newdata),
      calibration = calibration,
      verbosity = 0L
    )
  }
  expect_length(bound(complete, complete)@lower, 40L)
  refused(bound(complete, incomplete), "`calibration`")
  refused(bound(incomplete, complete), "`newdata`")
  renamed <- complete
  names(renamed)[[2L]] <- "z"
  expect_error(bound(complete, renamed), "`calibration`", fixed = TRUE)

  explained <- function(newdata, background) {
    explain(
      model,
      features(newdata),
      background = features(background),
      verbosity = 0L
    )
  }
  expect_no_error(explained(complete, complete))
  refused(explained(incomplete, complete), "`newdata`")
  refused(explained(complete, incomplete), "`background`")

  refused(
    bias_variance(
      dat[1:80, ],
      hyperparameters = setup_GLM(),
      dat_test = incomplete,
      resampler_config = setup_StratBoot(n_resamples = 2L),
      verbosity = 0L
    ),
    "`dat_test`"
  )

  folds <- train(
    dat[1:80, ],
    hyperparameters = setup_GLM(),
    outer_resampling_config = setup_KFold(4L),
    verbosity = 0L
  )
  expect_length(bound(complete, NULL, folds)@lower, 40L)
  refused(bound(incomplete, NULL, folds), "`newdata`")

  # The model's preprocessing completes both sets.
  imputing <- train(
    dat[1:80, ],
    hyperparameters = setup_GLM(),
    preprocessor_config = setup_SupervisedPreprocessor(impute = TRUE),
    verbosity = 0L
  )
  expect_length(bound(incomplete, incomplete, imputing)@lower, 40L)
  expect_false(anyNA(bound(incomplete, incomplete, imputing)@lower))
})


test_that("a meta-learner refuses an incomplete case by the user's column", {
  set.seed(2026)
  dat <- data.frame(a = rnorm(200), b = runif(200))
  dat[["y"]] <- dat[["a"]] + dat[["b"]] + rnorm(200, sd = 0.1)
  incomplete <- dat[1:30, ]
  incomplete[["a"]][c(3L, 8L)] <- NA
  library_entries <- list(setup_GLM(), setup_CART())
  stack <- function(...) {
    train(
      dat,
      hyperparameters = setup_SuperLearner(
        base_learners = library_entries,
        inner_resampling_config = setup_KFold(3L),
        ...
      ),
      verbosity = 0L
    )
  }
  expect_error(
    predict(stack(), features(incomplete)),
    "for GLM; `a` has some",
    fixed = TRUE,
    class = "rtemis_missing_data"
  )
  # A tree takes the missing prediction of the linear model.
  expect_false(anyNA(
    predict(stack(meta_learner = setup_CART()), features(incomplete))
  ))

  # The expert a case is routed to decides, so `predict()` can return NA.
  routed <- train(
    dat,
    hyperparameters = setup_ConditionalSuperLearner(
      base_learners = library_entries,
      meta_learner = setup_CART(),
      inner_resampling_config = setup_KFold(3L)
    ),
    verbosity = 0L
  )
  expect_true(anyNA(predict(routed, features(incomplete))))
  config <- setup_SplitConformal(alpha = 0.2)
  expect_error(
    conformal(
      routed,
      features(incomplete),
      calibration = dat,
      config = config,
      verbosity = 0L
    ),
    "Each case in `newdata` must have a prediction",
    class = "rtemis_missing_data"
  )
  expect_error(
    conformal(
      routed,
      features(dat),
      calibration = incomplete,
      config = config,
      verbosity = 0L
    ),
    "Each case in `calibration` must have a prediction",
    class = "rtemis_missing_data"
  )
})


test_that("conformal() refuses a calibration case without an outcome", {
  set.seed(2026)
  dat <- data.frame(a = rnorm(100))
  dat[["y"]] <- dat[["a"]] + rnorm(100, sd = 0.2)
  model <- train(dat[1:50, ], hyperparameters = setup_GLM(), verbosity = 0L)
  calibration <- dat[51:100, ]
  calibration[["y"]][[4L]] <- NA
  expect_error(
    conformal(
      model,
      features(dat),
      calibration = calibration,
      verbosity = 0L
    ),
    "1 of 50 lack one",
    class = "rtemis_missing_data"
  )
})

# Column names of expanded factors ----
test_that("a factor whose expanded columns share a name with a predictor is refused", {
  set.seed(1)
  n <- 120L
  dat <- data.frame(
    x1 = factor(sample(c("a", "0", "1"), n, TRUE), levels = c("a", "0", "1")),
    x10 = rnorm(n),
    y = rnorm(n)
  )
  refused <- function(dat, hyperparameters) {
    expect_error(
      train(dat, hyperparameters = hyperparameters, verbosity = 0L),
      "distinct column names.*`x1_?0`",
      class = "rtemis_input_error"
    )
  }
  # The model matrix names a column `x10`.
  refused(dat, setup_GLM())
  skip_if_not_installed("glmnet")
  refused(dat, setup_GLMNET(lambda = 0.01))
  skip_if_not_installed("survival")
  surv <- dat[c("x1", "x10")]
  surv[["time"]] <- rexp(n)
  surv[["event"]] <- rbinom(n, 1L, 0.7)
  surv <- set_survival_outcome(surv, time = "time", event = "event")
  refused(surv, setup_AFT())
  # The baseline level has no column of its own in a model matrix.
  dat[["x1"]] <- factor(dat[["x1"]], levels = c("0", "a", "1"))
  expect_s7_class(
    train(dat, hyperparameters = setup_GLM(), verbosity = 0L),
    Regression
  )
})

test_that("one-hot encoding refuses columns of one name", {
  dat <- data.frame(g = factor(c("a", "b", "a")), g_a = 1:3, y = 1:3)
  for (x in list(dat, data.table::as.data.table(dat))) {
    expect_error(
      one_hot(x, verbosity = 0L),
      "`g_a`",
      class = "rtemis_input_error"
    )
  }
  # The in-place encoder leaves the table as it was.
  dt <- data.table::as.data.table(dat)
  expect_error(dt_set_one_hot(dt, verbosity = 0L), class = "rtemis_input_error")
  expect_identical(dt, data.table::as.data.table(dat))
  names(dat)[[2L]] <- "h"
  expect_named(one_hot(dat, verbosity = 0L), c("g_a", "g_b", "h", "y"))
})

# Convergence of GLMNET ----
test_that("the last solution of a glmnet path predicts as the path at that penalty", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("survival")
  set.seed(1)
  x <- matrix(rnorm(600), 150, 4, dimnames = list(NULL, letters[1:4]))
  outcomes <- list(
    gaussian = x[, 1] + rnorm(150),
    binomial = factor(rbinom(150, 1, plogis(x[, 1]))),
    multinomial = factor(sample(c("a", "b", "c"), 150, TRUE)),
    cox = survival::Surv(rexp(150, exp(x[, 1])), rbinom(150, 1, 0.7))
  )
  for (family in names(outcomes)) {
    path <- do.call(
      glmnet::glmnet,
      c(
        list(x, outcomes[[family]], family = family),
        if (family == "cox") list(cox.ties = "efron")
      )
    )
    smallest <- min(path[["lambda"]])
    last <- last_glmnet_solution(path)
    expect_identical(last[["lambda"]], smallest)
    expect_equal(
      predict(last, newx = x, type = "response"),
      predict(path, newx = x, type = "response", s = smallest),
      ignore_attr = TRUE,
      info = family
    )
    # One matrix, or one for each class.
    coefficients <- function(...) lapply(c(coef(...)), as.vector)
    expect_equal(
      unname(coefficients(last)),
      unname(coefficients(path, s = smallest)),
      info = family
    )
  }
})

test_that("GLMNET that diverges from zero is fitted along a path", {
  skip_if_not_installed("glmnet")
  # A nearly separated rare class beside a heavy-tailed predictor.
  set.seed(7)
  a <- rnorm(200L)
  dat <- data.frame(a = a, b = rbinom(200L, 1, 0.02), c = rexp(200L)^5)
  dat[["y"]] <- factor(as.integer(a + 0.1 * rnorm(200L) > 1.7))
  design <- glmnet_design_matrix(features(dat))
  direct <- suppressWarnings(glmnet::glmnet(
    design,
    outcome(dat),
    family = "binomial",
    lambda = 0.001
  ))
  expect_identical(direct[["jerr"]], -1L)
  expect_no_warning(
    mod <- train(
      dat,
      hyperparameters = setup_GLMNET(lambda = 0.001),
      verbosity = 0L
    )
  )
  expect_identical(mod@model[["lambda"]], 0.001)
  expect_gt(length(unique(mod@predicted_prob_training)), 2L)
})

test_that("a GLMNET fit that does not converge along the path raises an error", {
  skip_if_not_installed("glmnet")
  set.seed(1)
  x <- matrix(rnorm(200), 50, 4)
  expect_error(
    glmnet_at_lambda(
      list(
        x = x,
        y = x[, 1] + rnorm(50),
        family = "gaussian",
        control = list(maxit = 1)
      ),
      lambda = 1e-6
    ),
    "did not converge at `lambda`",
    class = "rtemis_runtime_error"
  )
})

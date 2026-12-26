# test_XGBoost.R
# ::rtemis::
# 2026- EDG rtemis.org

# Classification and regression with XGBoost. `test_Survival.R` covers its
# survival model.

skip_on_cran()
skip_if_not_installed("xgboost")

.serial <- setup_SerialExecution(seed = 1L)
.fit <- function(x, ..., dat_validation = NULL) {
  train(
    x,
    dat_validation = dat_validation,
    hyperparameters = setup_XGBoost(...),
    execution_config = .serial,
    verbosity = 0L
  )
}
.regression <- data.table::copy(mtcars)
rownames(.regression) <- NULL
.regression <- set_outcome(.regression, "mpg")
.binary <- droplevels(iris[51:150, ])


# %% Fit ----
test_that("the fit is xgb.train() with the declared parameters", {
  model <- .fit(
    .regression,
    force_nrounds = 15L,
    learning_rate = 0.2,
    max_depth = 3L,
    reg_lambda = 2
  )
  x <- as.matrix(features(.regression))
  reference <- xgboost::xgb.train(
    params = list(
      objective = "reg:squarederror",
      learning_rate = 0.2,
      max_depth = 3L,
      reg_lambda = 2,
      nthread = 1L
    ),
    data = xgboost::xgb.DMatrix(x, label = outcome(.regression), nthread = 1L),
    nrounds = 15L
  )
  expect_equal(
    as.numeric(fitted(model)),
    as.numeric(predict(reference, x)),
    tolerance = 1e-6
  )
  expect_identical(model@hyperparameters[["objective"]], "reg:squarederror")
})

test_that("every table class trains the same model", {
  skip_if_not_installed("tibble")
  reference <- .fit(iris, force_nrounds = 5L)
  for (make in list(data.table::as.data.table, tibble::as_tibble)) {
    model <- .fit(make(iris), force_nrounds = 5L)
    expect_identical(
      predict(model, features(make(iris))),
      predict(reference, features(iris))
    )
  }
})

test_that("probabilities belong to the classes in level order", {
  for (x in list(.binary, iris)) {
    model <- .fit(x, force_nrounds = 20L)
    accuracy <- mean(as.character(fitted(model)) == outcome(x))
    expect_gt(accuracy, 0.95)
    # One case is a case, not a vector of classes.
    two <- as.matrix(predict(model, features(x)[1:2, ]))
    one <- as.matrix(predict(model, features(x)[1L, ]))
    expect_equal(one, two[1L, , drop = FALSE])
  }
  expect_identical(model@hyperparameters[["objective"]], "multi:softprob")
})

test_that("an objective of another task is refused", {
  expect_error(
    .fit(.regression, force_nrounds = 2L, objective = "binary:logistic"),
    "`objective` must be one of"
  )
  expect_error(
    .fit(iris, force_nrounds = 2L, objective = "binary:logistic"),
    "classification of 3 classes"
  )
})

test_that("factors are split as categories and missing values are allowed", {
  set.seed(1)
  n <- 300L
  g <- factor(sample(letters[1:6], n, TRUE))
  # Alternating effects: no split on the order of the codes separates them.
  x <- data.frame(g, a = rnorm(n), y = as.numeric(as.integer(g) %% 2L) * 4)
  x[["a"]][1:20] <- NA
  model <- .fit(
    x,
    force_nrounds = 1L,
    max_depth = 1L,
    learning_rate = 1,
    reg_lambda = 0
  )
  expect_equal(as.numeric(fitted(model)), x[["y"]], tolerance = 1e-5)
  # The codes come from the training levels, whatever levels new data carries.
  newdata <- data.frame(g = factor(c("e", "b")), a = 0)
  newdata[["g"]] <- factor(newdata[["g"]], levels = levels(g))
  expect_equal(as.numeric(predict(model, newdata)), c(4, 0), tolerance = 1e-5)
})

test_that("a monotone constraint holds", {
  set.seed(1)
  a <- runif(200)
  x <- data.frame(a, y = sin(8 * a) + rnorm(200, sd = 0.1))
  model <- .fit(x, force_nrounds = 30L, monotone_constraints = 1L)
  predicted <- predict(model, data.frame(a = seq(0, 1, 0.01)))
  expect_true(all(diff(as.numeric(predicted)) >= 0))
  expect_error(.fit(x, force_nrounds = 2L, monotone_constraints = c(1L, 0L)))
})


# %% Early stopping ----
test_that("a validation set selects the iterations a model predicts with", {
  set.seed(3)
  x <- as.data.frame(matrix(rnorm(300 * 4), 300))
  x[["y"]] <- x[[1L]] + rnorm(300)
  # A tuning fit, the kind that selects `nrounds`.
  model <- train(
    x[1:200, ],
    dat_validation = x[201:300, ],
    hyperparameters = update(
      setup_XGBoost(learning_rate = 0.3, max_nrounds = 200L),
      list(),
      tuned = TUNED_STATUS_TUNING
    ),
    execution_config = .serial,
    verbosity = 0L
  )
  best <- rtemis:::xgboost_best_iteration(model@model)
  curve <- get_learning_curve(model)
  expect_identical(best, which.min(curve[["loss_validation"]]))
  expect_identical(attr(curve, "selected"), best)
  expect_lt(best, nrow(curve))
  # The reported validation loss is the loss of the predictions.
  predicted <- as.numeric(predict(model, features(x[201:300, ])))
  expect_equal(
    sqrt(mean((predicted - x[["y"]][201:300])^2)),
    curve[["loss_validation"]][[best]],
    tolerance = 1e-5
  )
})

test_that("tuning selects nrounds and the final fit trains that many", {
  model <- train(
    .regression,
    hyperparameters = setup_XGBoost(
      learning_rate = tune_over(0.1, 0.3),
      max_nrounds = 50L
    ),
    tuner_config = setup_GridSearch(setup_KFold(3L, seed = 1L)),
    execution_config = .serial,
    verbosity = 0L
  )
  nrounds <- model@hyperparameters[["nrounds"]]
  expect_true(
    nrounds %in% model@tuner@tuning_results[["param_grid"]][["nrounds"]]
  )
  expect_identical(
    as.integer(xgboost::xgb.get.num.boosted.rounds(model@model)),
    nrounds
  )
})


# %% Importance and explanation ----
test_that("importance covers every predictor", {
  model <- .fit(.regression, force_nrounds = 1L, max_depth = 1L)
  importance <- varimp_table(get_varimp(model))
  expect_setequal(importance[["variable"]], names(features(.regression)))
  expect_equal(sum(importance[["Gain"]]), 1)
  # A constant outcome gives trees without a split.
  constant <- .regression
  constant[["mpg"]] <- 1
  flat <- .fit(constant, force_nrounds = 2L)
  expect_true(all(
    varimp_table(get_varimp(flat))[["Gain"]] == 0
  ))
})

test_that("SHAP contributions add up to the margin", {
  for (x in list(.regression, .binary, iris)) {
    model <- .fit(x, force_nrounds = 10L)
    explained <- explain(model, features(x)[1:5, ], verbosity = 0L)
    expect_s7_class(explained, rtemis:::Explanation)
    out <- rtemis:::explain_super(
      model@model,
      as.data.frame(features(x)[1:5, ]),
      background = NULL,
      estimator = "TreeSHAP",
      perturbation = "conditional",
      scale = "margin",
      type = model@type
    )
    for (k in seq_along(out[["phi"]])) {
      expect_equal(
        rowSums(out[["phi"]][[k]]) + out[["baseline"]][[k]],
        out[["predicted"]][, k],
        tolerance = 1e-4
      )
    }
  }
})


# %% Persistence ----
test_that("a saved model predicts the same after reading", {
  model <- .fit(iris, force_nrounds = 5L)
  file <- withr::local_tempfile(fileext = ".rds")
  saveRDS(model, file)
  back <- readRDS(file)
  expect_identical(
    predict(back, features(iris)),
    predict(model, features(iris))
  )
})


# %% Write-up ----
test_that("the write-up states the objective and leaves out survival parameters", {
  model <- train(
    .binary,
    hyperparameters = setup_XGBoost(
      max_nrounds = 20L,
      max_depth = tune_over(2L, 4L)
    ),
    tuner_config = setup_GridSearch(setup_KFold(2L, seed = 1L)),
    execution_config = .serial,
    verbosity = 0L
  )
  report <- writeup(model)
  text <- paste(unlist(to_json(report)), collapse = " ")
  expect_match(text, "early stopping", fixed = TRUE)
  expect_match(text, "binary:logistic", fixed = TRUE)
  rows <- report@hyperparameters
  expect_setequal(
    rows[["name"]][!rows[["applies"]]],
    c("aft_loss_distribution", "aft_loss_distribution_scale")
  )
})

# %% Refusals ----

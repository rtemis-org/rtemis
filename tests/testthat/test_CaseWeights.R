# test_CaseWeights.R
# ::rtemis::
# 2026- EDG rtemis.org

# %% Fixtures ----
n <- 160L
set.seed(2026L)
features_dat <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
signal <- features_dat[["x1"]] - 0.5 * features_dat[["x2"]]
regression_dat <- data.frame(features_dat, y = signal + rnorm(n, sd = 0.5))
binary_dat <- data.frame(
  features_dat,
  y = factor(ifelse(signal + rnorm(n) > 0.3, "yes", "no"))
)
survival_dat <- set_survival_outcome(
  data.frame(
    features_dat,
    time = ceiling(rexp(n, rate = exp(signal) / 10)),
    event = runif(n) < 0.7
  ),
  time = "time",
  event = "event"
)
# Whole numbers, so that a weight can also be written as repeated cases.
counts <- rep(c(0, 1, 3, 2), length.out = n)
in_training <- seq_len(n) <= 110L
serial <- setup_SerialExecution(seed = 1L)
grid_config <- setup_GridSearch(
  resampler_config = setup_KFold(n_resamples = 3L, seed = 7L)
)

survival_prediction <- local({
  mod <- train(
    survival_dat[in_training, ],
    hyperparameters = setup_CART(),
    verbosity = 0L
  )
  function(dat) predict(mod, features(dat))
})


# %% Weighted metrics ----
test_that("unit weights give the exported metrics", {
  set.seed(1L)
  predicted <- signal + rnorm(n, sd = 0.2)
  expect_equal(
    rtemis:::weighted_metrics(regression_dat[["y"]], predicted, rep(1, n)),
    unlist(regression_metrics(regression_dat[["y"]], predicted)@metrics)
  )

  # Two decimals, so that scores tie.
  prob <- round(stats::plogis(signal), 2L)
  labels <- factor(ifelse(prob > 0.5, "yes", "no"), levels = c("no", "yes"))
  expect_equal(
    rtemis:::weighted_metrics(
      binary_dat[["y"]],
      labels,
      rep(1, n),
      predicted_prob = matrix(prob, ncol = 1L)
    ),
    unlist(
      classification_metrics(
        binary_dat[["y"]],
        labels,
        prob
      )@metrics[["overall"]]
    )
  )

  held_out <- survival_dat[!in_training, ]
  prediction <- survival_prediction(held_out)
  expect_equal(
    rtemis:::weighted_metrics(
      outcome(held_out),
      prediction,
      rep(1, sum(!in_training)),
      true_training = outcome(survival_dat[in_training, ]),
      weights_training = rep(1, sum(in_training))
    ),
    unlist(
      survival_metrics(
        outcome(held_out),
        prediction,
        true_training = outcome(survival_dat[in_training, ])
      )@metrics
    )
  )
})

test_that("a whole weight counts a case that many times, and 0 removes it", {
  repeated <- rep(seq_len(n), counts)
  set.seed(2L)
  predicted <- signal + rnorm(n, sd = 0.2)
  expect_equal(
    rtemis:::weighted_metrics(regression_dat[["y"]], predicted, counts),
    unlist(
      regression_metrics(
        regression_dat[["y"]][repeated],
        predicted[repeated]
      )@metrics
    )
  )

  prob <- round(stats::plogis(signal), 2L)
  labels <- factor(ifelse(prob > 0.5, "yes", "no"), levels = c("no", "yes"))
  expect_equal(
    rtemis:::weighted_metrics(
      binary_dat[["y"]],
      labels,
      counts,
      predicted_prob = matrix(prob, ncol = 1L)
    ),
    unlist(
      classification_metrics(
        binary_dat[["y"]][repeated],
        labels[repeated],
        prob[repeated]
      )@metrics[["overall"]]
    )
  )

  species <- iris[["Species"]]
  guess <- species
  guess[c(3L, 60L, 71L, 120L)] <- c(
    "virginica",
    "setosa",
    "virginica",
    "versicolor"
  )
  species_counts <- rep(c(2, 0, 1), length.out = 150L)
  species_repeated <- rep(seq_len(150L), species_counts)
  expect_equal(
    rtemis:::weighted_metrics(species, guess, species_counts),
    unlist(
      classification_metrics(
        species[species_repeated],
        guess[species_repeated]
      )@metrics[["overall"]]
    )
  )

  # The censoring weights come from the weighted training cases.
  held_out <- survival_dat[!in_training, ]
  held_out_repeated <- rep(seq_len(nrow(held_out)), counts[!in_training])
  training_outcome <- outcome(survival_dat[in_training, ])
  expect_equal(
    rtemis:::weighted_metrics(
      outcome(held_out),
      survival_prediction(held_out),
      counts[!in_training],
      true_training = training_outcome,
      weights_training = counts[in_training]
    ),
    unlist(
      survival_metrics(
        outcome(held_out)[held_out_repeated],
        survival_prediction(held_out[held_out_repeated, ]),
        true_training = training_outcome[
          rep(seq_len(sum(in_training)), counts[in_training])
        ]
      )@metrics
    )
  )
})

test_that("the scale of the weights has no effect", {
  set.seed(3L)
  weights <- runif(n)
  prob <- stats::plogis(signal)
  labels <- factor(ifelse(prob > 0.5, "yes", "no"), levels = c("no", "yes"))
  score <- function(w) {
    rtemis:::weighted_metrics(
      binary_dat[["y"]],
      labels,
      w,
      predicted_prob = matrix(prob, ncol = 1L)
    )
  }
  expect_equal(score(weights), score(weights * 1e-6))
  expect_equal(score(weights), score(weights * 1e6))
})

test_that("weighted AUC is the weighted share of ordered pairs", {
  set.seed(4L)
  weights <- runif(n)
  positive <- binary_dat[["y"]] == "yes"
  score <- round(stats::plogis(signal), 1L)
  difference <- outer(score[positive], score[!positive], "-")
  pairs <- outer(weights[positive], weights[!positive])
  expect_equal(
    rtemis:::weighted_auc(positive, score, weights),
    sum(pairs * ((difference > 0) + 0.5 * (difference == 0))) / sum(pairs)
  )
  expect_true(is.nan(rtemis:::weighted_auc(rep(TRUE, n), score, weights)))
})

test_that("fractional weights leave no rounding residue", {
  # 0.1 + 0.2 - 0.3 is not 0, so a count of true negatives by difference is
  # positive where every negative is a false positive.
  truth <- factor(c("yes", "no", "no", "no"), levels = c("no", "yes"))
  guess <- factor(rep("yes", 4L), levels = c("no", "yes"))
  out <- rtemis:::weighted_metrics(truth, guess, c(0.7, 0.1, 0.2, 0.3))
  expect_identical(out[["specificity"]], 0)

  # The last case is censored, so the probability of being uncensored ends at 0.
  y <- survival_outcome(c(1, 2, 3, 3, 3), c(0, 1, 1, 0, 0))
  uncensored <- rtemis:::censoring_survival(y, c(0.1, 0.3, 0.7, 0.1, 0.2))
  expect_identical(uncensored(3), 0)
  expect_equal(uncensored(1), 1 - 0.1 / 1.4)
})

test_that("F1 is 0 for a class with no correct prediction", {
  truth <- factor(c("a", "a", "b"), levels = c("a", "b", "c"))
  guess <- factor(c("a", "a", "a"), levels = c("a", "b", "c"))
  per_class <- classification_metrics(truth, guess)@metrics[["class"]]
  expect_equal(per_class[["f1"]], c(0.8, 0, NaN))
})


# %% Checks ----
test_that("train() refuses weights that do not fit the data", {
  fit <- function(...) {
    train(
      regression_dat[in_training, ],
      dat_validation = regression_dat[!in_training, ],
      hyperparameters = setup_CART(),
      verbosity = 0L,
      ...
    )
  }
  expect_error(fit(weights = 1:3), "`weights` must have one value per training")
  expect_error(
    fit(weights_validation = 1:3),
    "`weights_validation` must have one value per validation case: 50 values"
  )
  expect_error(
    fit(weights_validation = rep(0, 50L)),
    "`weights_validation` must hold a value above 0"
  )
  expect_error(
    fit(weights = rep(-1, 110L)),
    "`weights` must hold no negative value"
  )
  expect_error(
    train(
      regression_dat,
      weights_validation = rep(1, 50L),
      hyperparameters = setup_CART(),
      verbosity = 0L
    ),
    "`weights_validation` must come with `dat_validation`"
  )
})

test_that("a config passed by position is reported", {
  expect_error(
    train(regression_dat, NULL, NULL, NULL, setup_SupervisedPreprocessor()),
    "`weights_validation` must be a numeric vector.*Pass each config by name"
  )
})

test_that("weights of one set are refused where the validation set selects", {
  fit <- function(hyperparameters, ...) {
    train(
      regression_dat[in_training, ],
      dat_validation = regression_dat[!in_training, ],
      hyperparameters = hyperparameters,
      verbosity = 0L,
      ...
    )
  }
  expect_error(
    fit(setup_LINAD(max_leaves = 3L), weights = counts[in_training]),
    "`weights` must come with `weights_validation`: LINAD"
  )
  expect_error(
    fit(setup_LINAD(max_leaves = 3L), weights_validation = rep(1, 50L)),
    "`weights_validation` must come with `weights`: LINAD"
  )
  # Without a choice on the validation set, one set of weights is enough.
  expect_no_error(fit(
    setup_LINAD(max_leaves = 3L, force_max_leaves = TRUE),
    weights = counts[in_training]
  ))
  expect_no_error(fit(setup_CART(), weights = counts[in_training]))
})

test_that("weights and inverse frequency weighting are refused together", {
  expect_error(
    train(
      binary_dat,
      hyperparameters = setup_CART(
        maxdepth = tune_over(2L, 3L),
        ifw = tune_over(TRUE, FALSE)
      ),
      weights = counts,
      verbosity = 0L
    ),
    "Case weights and `ifw = TRUE` must not be combined"
  )
})

test_that("weighted tuning refuses resamples that cannot be scored", {
  tuned <- setup_CART(maxdepth = tune_over(2L, 3L))
  expect_error(
    train(
      regression_dat,
      hyperparameters = tuned,
      tuner_config = setup_GridSearch(resampler_config = setup_LOOCV()),
      weights = counts,
      verbosity = 0L
    ),
    "not leave-one-out"
  )
  expect_error(
    train(
      regression_dat,
      hyperparameters = tuned,
      tuner_config = setup_GridSearch(
        resampler_config = setup_Custom(list(1:80, 81:160))
      ),
      weights = rep(c(0, 1), each = 80L),
      verbosity = 0L
    ),
    "resample 1 of 2 every weight was 0"
  )
})


# %% Inverse frequency weighting ----
test_that("inverse frequency weights of both sets come from the training outcome", {
  y <- factor(rep(c("a", "b"), c(8L, 2L)))
  y_validation <- factor(c("a", "b", "b"), levels = c("a", "b"))
  out <- rtemis:::ifw_case_weights(y, y_validation, verbosity = 0L)
  expect_equal(out[["weights"]], rep(c(1, 4), c(8L, 2L)))
  expect_equal(out[["weights_validation"]], c(1, 4, 4))
  expect_error(
    rtemis:::ifw_case_weights(
      factor(c("a", "b"), levels = c("a", "b", "c")),
      verbosity = 0L
    ),
    "class 'c' had none"
  )
})


# %% Tuning ----
test_that("tuning ranks combinations by weighted metrics", {
  hyperparameters <- setup_CART(maxdepth = tune_over(1L, 4L))
  fit <- function(weights) {
    train(
      regression_dat,
      hyperparameters = hyperparameters,
      tuner_config = grid_config,
      execution_config = serial,
      weights = weights,
      verbosity = 0L
    )
  }
  set.seed(5L)
  weights <- runif(n)
  mod <- fit(weights)
  results <- mod@tuner@tuning_results
  expect_true(results[["case_weighted"]])

  # Recomputed fit by fit: each resample counts once.
  resamples <- resample(regression_dat, setup_KFold(3L, seed = 7L))@resamples
  expected <- vapply(
    c(1L, 4L),
    function(depth) {
      mean(vapply(
        resamples,
        function(idx) {
          cell <- train(
            regression_dat[idx, ],
            hyperparameters = setup_CART(maxdepth = depth),
            weights = weights[idx],
            verbosity = 0L
          )
          held_out <- regression_dat[-idx, ]
          stats::weighted.mean(
            (held_out[["y"]] - predict(cell, features(held_out)))^2,
            weights[-idx]
          )
        },
        numeric(1L)
      ))
    },
    numeric(1L)
  )
  expect_equal(results[["validation"]][["mse"]], expected)

  # Unit weights change nothing.
  unweighted <- fit(NULL)@tuner@tuning_results
  expect_false(unweighted[["case_weighted"]])
  expect_equal(
    fit(rep(1, n))@tuner@tuning_results[["validation"]],
    unweighted[["validation"]]
  )
})

test_that("the metrics of a weighted model count each case once", {
  mod <- train(
    regression_dat[in_training, ],
    dat_test = regression_dat[!in_training, ],
    hyperparameters = setup_CART(),
    weights = counts[in_training],
    verbosity = 0L
  )
  expect_equal(
    mod@metrics_test@metrics,
    regression_metrics(
      regression_dat[["y"]][!in_training],
      mod@predicted_test
    )@metrics
  )
})

test_that("tuning takes leave-one-out and custom resamples", {
  dat <- regression_dat[1:20, ]
  fit <- function(resampler) {
    train(
      dat,
      hyperparameters = setup_CART(maxdepth = tune_over(1L, 2L)),
      tuner_config = setup_GridSearch(resampler_config = resampler),
      execution_config = serial,
      verbosity = 0L
    )@tuner@tuning_results[["validation"]]
  }
  expect_true(all(is.finite(fit(setup_LOOCV())[["mse"]])))
  expect_true(all(is.finite(
    fit(setup_Custom(list(1:12, 6:20)))[["mse"]]
  )))
})


# %% Algorithms ----
# A validation case with a weight of 0 is a case that is not there, so a fit
# with it equals the fit without it.
validation_fit <- function(hyperparameters, dat, drop_zero) {
  held_out <- dat[!in_training, ]
  weights_validation <- counts[!in_training]
  if (drop_zero) {
    held_out <- held_out[weights_validation > 0, ]
    weights_validation <- weights_validation[weights_validation > 0]
  }
  rtemis:::train_(
    hyperparameters,
    x = dat[in_training, ],
    weights = rep(1, sum(in_training)),
    dat_validation = held_out,
    weights_validation = weights_validation,
    execution_config = serial,
    verbosity = 0L
  )[["model"]]
}

test_that("LINAD weights the choice of its size", {
  for (patience in list(NULL, 1L)) {
    hyperparameters <- setup_LINAD(max_leaves = 6L, patience = patience)
    weighted <- validation_fit(hyperparameters, regression_dat, FALSE)
    removed <- validation_fit(hyperparameters, regression_dat, TRUE)
    expect_equal(weighted@leaf_curve, removed@leaf_curve)
    expect_identical(weighted@n_leaves, removed@n_leaves)
  }
  # The curve is the weighted mean of the validation loss.
  unweighted <- rtemis:::train_(
    setup_LINAD(max_leaves = 6L),
    x = regression_dat[in_training, ],
    dat_validation = regression_dat[!in_training, ],
    verbosity = 0L
  )[["model"]]
  weighted <- validation_fit(
    setup_LINAD(max_leaves = 6L),
    regression_dat,
    FALSE
  )
  expect_false(isTRUE(all.equal(unweighted@leaf_curve, weighted@leaf_curve)))
})

test_that("LightGBM and XGBoost weight the choice of the number of rounds", {
  skip_if_not_installed("lightgbm")
  # The state of a tuning cell, where early stopping selects `nrounds`.
  in_tuning <- function(hyperparameters) {
    update(
      hyperparameters,
      list(),
      tuned = rtemis:::TUNED_STATUS_TUNING
    )
  }
  lightgbm_loss <- function(drop_zero) {
    model <- validation_fit(
      in_tuning(setup_LightGBM()),
      regression_dat,
      drop_zero
    )
    unlist(model[["record_evals"]][["validation"]][["l2"]][["eval"]])
  }
  expect_equal(lightgbm_loss(FALSE), lightgbm_loss(TRUE))

  skip_if_not_installed("xgboost")
  xgboost_loss <- function(drop_zero) {
    model <- validation_fit(
      in_tuning(setup_XGBoost()),
      regression_dat,
      drop_zero
    )
    attributes(model)[["evaluation_log"]][["validation_rmse"]]
  }
  expect_gt(length(xgboost_loss(FALSE)), 0L)
  expect_equal(xgboost_loss(FALSE), xgboost_loss(TRUE), tolerance = 1e-6)
})

test_that("MLP weights its validation loss over cases, not batches", {
  skip_if_no_torch()
  fit <- function(drop_zero, weights_scale = 1) {
    held_out <- regression_dat[!in_training, ]
    weights_validation <- counts[!in_training] * weights_scale
    # Sorted, so that the first batches hold weights of 0 alone.
    order_by_weight <- order(weights_validation)
    held_out <- held_out[order_by_weight, ]
    weights_validation <- weights_validation[order_by_weight]
    if (drop_zero) {
      held_out <- held_out[weights_validation > 0, ]
      weights_validation <- weights_validation[weights_validation > 0]
    }
    rtemis:::train_(
      setup_MLP(hidden_units = 4L, max_epochs = 3L, batch_size = 8L, seed = 1L),
      x = regression_dat[in_training, ],
      dat_validation = held_out,
      weights_validation = weights_validation,
      execution_config = serial,
      verbosity = 0L
    )[["model"]]@history[["loss_validation"]]
  }
  expect_equal(fit(FALSE), fit(TRUE), tolerance = 1e-5)
  expect_equal(fit(FALSE), fit(FALSE, weights_scale = 10), tolerance = 1e-5)
})


# %% Config ----
test_that("a config reads the weights of the training and the validation set", {
  dat <- data.frame(w = counts, regression_dat)
  config <- function(dat_validation, dat_test = NULL) {
    setup_SuperConfigLive(
      dat_training = dat[in_training, ],
      dat_validation = dat_validation,
      dat_test = dat_test,
      weights = "w",
      hyperparameters = setup_LINAD(max_leaves = 4L),
      verbosity = 0L
    )
  }
  from_config <- train(
    config(dat[!in_training, ], regression_dat[!in_training, ])
  )
  direct <- train(
    regression_dat[in_training, ],
    dat_validation = regression_dat[!in_training, ],
    hyperparameters = setup_LINAD(max_leaves = 4L),
    weights = counts[in_training],
    weights_validation = counts[!in_training],
    verbosity = 0L
  )
  expect_equal(from_config@model@leaf_curve, direct@model@leaf_curve)
  expect_error(
    train(config(regression_dat[!in_training, ])),
    "`weights` must name a column of the validation data"
  )
})


# %% Record ----
test_that("the record and the write-up state the case weights", {
  mod <- train(
    regression_dat[in_training, ],
    dat_validation = regression_dat[!in_training, ],
    hyperparameters = setup_CART(maxdepth = tune_over(1L, 3L)),
    tuner_config = grid_config,
    weights = counts[in_training],
    weights_validation = counts[!in_training],
    execution_config = serial,
    verbosity = 0L
  )
  provenance <- record(mod)[["provenance"]]
  hash <- function(x) data_fingerprint(x)@hash
  expect_identical(
    provenance[["weights_training"]][["hash"]],
    hash(counts[in_training])
  )
  expect_identical(
    provenance[["weights_validation"]][["hash"]],
    hash(counts[!in_training])
  )
  expect_identical(
    provenance[["data_validation"]][["hash"]],
    hash(regression_dat[!in_training, ])
  )
  expect_null(provenance[["data_test"]])
  expect_true(record(mod)[["folds"]][[1L]][["tuning"]][["case_weighted"]])
  expect_output(print(mod@tuner), "case-weighted")
  text <- paste(utils::capture.output(print(writeup(mod))), collapse = " ")
  expect_match(text, "every reported metric +counts each case once")
})

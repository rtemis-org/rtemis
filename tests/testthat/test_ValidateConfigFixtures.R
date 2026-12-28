# test_ValidateConfigFixtures.R
# ::rtemis::
# 2026- EDG rtemis.org

# The fixture corpus: one bad `(config, data)` pair per diagnostic code,
# asserting the exact code and severity, plus a clean pair that must come back
# empty.
#
# This corpus is permanent and grows. A code added to `DIAGNOSTIC_CODES` without
# a fixture fails "every code has a fixture" below, so the coverage claim is
# checked rather than asserted.
#
# Fixtures are small and synthetic, and built here rather than read from disk:
# a check is about the *shape* of a dataset -- a rare class, a constant column,
# a gap in the outcome -- and a constructed frame says which shape it is
# testing, where a data file only shows it.

.supervised_schema <- "https://schema.rtemis.org/supervised/r/v1/schema.json"

# The smallest config that reconstructs: a schema and an algorithm.
.config <- function(algorithm = "LightRF", ...) {
  c(
    list(
      `$schema` = .supervised_schema,
      hyperparameters = list(algorithm = algorithm)
    ),
    list(...)
  )
}

# The unsupervised documents, whose columns are named inside the algorithm's
# own config. The smallest that reconstructs: a schema and an algorithm.
.cluster_config <- function(...) {
  list(
    `$schema` = "https://schema.rtemis.org/cluster/r/v1/schema.json",
    clustering_config = c(list(algorithm = "KMeans"), list(...))
  )
}

.decompose_config <- function(...) {
  list(
    `$schema` = "https://schema.rtemis.org/decompose/r/v1/schema.json",
    decomposition_config = c(list(algorithm = "PCA"), list(...))
  )
}

.kfold <- function(n_resamples = 10L, ...) {
  list(type = "KFold", n_resamples = n_resamples, ...)
}

# `n` rows of two numeric predictors and a factor outcome with `minority` cases
# in its rarer class.
.balanced_data <- function(n = 40L, minority = NULL) {
  minority <- minority %||% (n %/% 2L)
  set.seed(2026L)
  data.frame(
    x1 = rnorm(n),
    x2 = rnorm(n),
    y = factor(rep(c("no", "yes"), times = c(n - minority, minority)))
  )
}

# The one finding a fixture is about. Fails loudly when a fixture stops
# isolating its code, which is the property that keeps the corpus honest.
.only <- function(diags, code) {
  expect_identical(
    diagnostic_codes(diags),
    code,
    info = paste0("expected exactly one ", code, " finding")
  )
  diags[[1L]]
}

# For the few shapes that trip two checks -- a column that is
# entirely missing is both un-imputable and non-varying -- pull out the one
# under test. Reach for `.only()` first; a fixture that needs this should say
# in a comment why both findings are right.
.finding <- function(diags, code) {
  codes <- diagnostic_codes(diags)
  expect_true(
    code %in% codes,
    info = paste0(code, " not among: ", paste(codes, collapse = ", "))
  )
  diags[[which(codes == code)[[1L]]]]
}

# `n` rows with one numeric predictor and a numeric outcome. Used where the
# fixture is about row counts rather than classes: with no factor outcome the
# class-balance check does not apply, so the finding under test stands alone.
.regression_data <- function(n) {
  set.seed(2026L)
  data.frame(x1 = rnorm(n), y = rnorm(n))
}


# %% The clean pair ----
test_that("a config that fits its data returns an empty Diagnostics", {
  out <- validate_config(
    .config(outer_resampling_config = .kfold(5L)),
    data = .balanced_data(60L)
  )
  expect_s7_class(out, Diagnostics)
  expect_length(out, 0L)
})


test_that("a clean regression pair returns an empty Diagnostics", {
  set.seed(2026L)
  dat <- data.frame(x1 = rnorm(50L), x2 = rnorm(50L), y = rnorm(50L))
  out <- validate_config(
    .config("GLM", outer_resampling_config = .kfold(5L)),
    data = dat
  )
  expect_length(out, 0L)
})


# %% OUTCOME_MISSING ----
test_that("OUTCOME_MISSING: the named outcome column is not in the data", {
  # rule: OUTCOME_MISSING/not-a-column
  d <- .only(
    validate_config(.config(), data = .balanced_data(), outcome = "readmit"),
    "OUTCOME_MISSING"
  )
  expect_identical(d@severity, "error")
  expect_identical(d@evidence[["outcome"]], "readmit")
  expect_identical(d@evidence[["columns"]], c("x1", "x2", "y"))
  expect_null(d@fix)
})


test_that("OUTCOME_MISSING ends the pass rather than cascading", {
  # The data would also trip FEATURE_CONSTANT; with no outcome resolved, every
  # check that reads one would be reporting on a column that is not there.
  dat <- .balanced_data()
  dat[["const"]] <- 1L
  out <- validate_config(.config(), data = dat, outcome = "nope")
  expect_identical(diagnostic_codes(out), "OUTCOME_MISSING")
})


# %% OUTCOME_TYPE_MISMATCH ----
test_that("OUTCOME_TYPE_MISMATCH: a character outcome rtemis cannot use", {
  # rule: OUTCOME_TYPE_MISMATCH/unusable-dtype
  # Only when the config declines to convert it. A delimited file carries no
  # types, so `character2factor` is what decides whether this column reaches the
  # learner as a factor or as a string rtemis cannot use -- and the config, not
  # the reader that measured the profile, is what says.
  dat <- data.frame(x1 = rnorm(20L), y = rep(c("no", "yes"), 10L))
  d <- .only(
    validate_config(.config(character2factor = FALSE), data = dat),
    "OUTCOME_TYPE_MISMATCH"
  )
  expect_identical(d@severity, "error")
  # The profile's vocabulary, not R's class name: "string" is what a polars
  # reader calls the same column, and the rule has to mean one thing in both.
  expect_identical(d@evidence[["outcome_dtype"]], "string")
})


test_that("a character outcome the config converts is not a finding", {
  # The other half, and the default: `character2factor` is TRUE, so the same
  # data and the same algorithm are clean. Without this pinned, the check above
  # reads as "rtemis cannot train on a CSV of labels", which is not true.
  dat <- data.frame(x1 = rnorm(20L), y = rep(c("no", "yes"), 10L))
  expect_identical(
    diagnostic_codes(validate_config(.config(), data = dat)),
    character()
  )
})


test_that("OUTCOME_TYPE_MISMATCH: positive_class on a numeric outcome", {
  # rule: OUTCOME_TYPE_MISMATCH/positive-class-on-numeric
  set.seed(2026L)
  dat <- data.frame(x1 = rnorm(30L), y = rnorm(30L))
  d <- .only(
    validate_config(.config(positive_class = "yes"), data = dat),
    "OUTCOME_TYPE_MISMATCH"
  )
  # A warning: `train()` ignores `positive_class` on a numeric outcome and
  # completes, so this must not stop a run that works.
  expect_identical(d@severity, "warning")
  expect_identical(d@evidence[["declared_task"]], "Classification")
  expect_identical(d@evidence[["data_task"]], "Regression")
})


test_that("a binary outcome held as 0/1 integers reads as regression", {
  # The scenario's own trap: readmission stored as 0/1 is numeric to rtemis, so
  # nothing declares classification and nothing is reported. Pinned so that a
  # future change to `declared_task()` is a deliberate one.
  set.seed(2026L)
  dat <- data.frame(x1 = rnorm(30L), readmit = rep(c(0L, 1L), 15L))
  expect_length(validate_config(.config(), data = dat), 0L)
})


test_that("OUTCOME_TYPE_MISMATCH: an algorithm for classification alone", {
  # rule: OUTCOME_TYPE_MISMATCH/algorithm-classifies-only
  dat <- .regression_data(40L)
  d <- .only(
    validate_config(.config("LogisticCalibration"), data = dat),
    "OUTCOME_TYPE_MISMATCH"
  )
  # `train()` refuses the same run.
  expect_identical(d@severity, "error")
  expect_identical(d@evidence[["data_task"]], "Regression")
  expect_error(
    train(
      dat,
      hyperparameters = setup_LogisticCalibration(),
      verbosity = 0L
    ),
    class = "rtemis_unsupported_error"
  )
})


# %% Survival outcomes ----
.survival_data <- function(n = 40L) {
  set.seed(2026L)
  data.frame(
    x1 = rnorm(n),
    x2 = rnorm(n),
    days = rexp(n),
    died = rep(c(TRUE, FALSE), length.out = n)
  )
}

.survival_outcome <- function(time = "days", event = "died") {
  setup_SurvivalOutcome(time = time, event = event, time_unit = "days")
}


test_that("a survival outcome in two columns is not a finding", {
  # The event is boolean, which is no predictor type, so this also shows that
  # neither column counts as a feature.
  expect_length(
    validate_config(
      .config("AFT"),
      data = .survival_data(),
      outcome = .survival_outcome()
    ),
    0L
  )
})


test_that("OUTCOME_MISSING: a survival outcome names two columns", {
  # rule: OUTCOME_MISSING/not-two-survival-columns
  for (outcome in list(
    .survival_outcome(event = "dead"),
    .survival_outcome(time = "day", event = "dead")
  )) {
    d <- .only(
      validate_config(
        .config("AFT"),
        data = .survival_data(),
        outcome = outcome
      ),
      "OUTCOME_MISSING"
    )
    expect_identical(d@severity, "error")
    expect_identical(d@evidence[["event"]], outcome@event)
  }
})


test_that("OUTCOME_TYPE_MISMATCH: a time column that holds no numbers", {
  # rule: OUTCOME_TYPE_MISMATCH/survival-time
  dat <- .survival_data()
  dat[["days"]] <- as.character(dat[["days"]])
  d <- .only(
    validate_config(.config("AFT"), data = dat, outcome = .survival_outcome()),
    "OUTCOME_TYPE_MISMATCH"
  )
  expect_identical(d@evidence[["outcome"]], "days")
  # The default `character2factor` reads the column as categorical.
  expect_identical(d@evidence[["outcome_dtype"]], "categorical")
})


test_that("OUTCOME_TYPE_MISMATCH: an event column that is no indicator", {
  # rule: OUTCOME_TYPE_MISMATCH/survival-event
  events <- list(rep(0:3, 10L), rep(c("yes", "no"), 20L))
  for (event in events) {
    dat <- .survival_data()
    dat[["died"]] <- event
    d <- .only(
      validate_config(
        .config("AFT"),
        data = dat,
        outcome = .survival_outcome()
      ),
      "OUTCOME_TYPE_MISMATCH"
    )
    expect_identical(d@evidence[["outcome"]], "died")
  }
})


test_that("OUTCOME_TYPE_MISMATCH: an algorithm without survival", {
  # rule: OUTCOME_TYPE_MISMATCH/algorithm-lacks-survival
  d <- .only(
    validate_config(
      .config("LightRF"),
      data = .survival_data(),
      outcome = .survival_outcome()
    ),
    "OUTCOME_TYPE_MISMATCH"
  )
  expect_identical(d@evidence[["algorithm"]], "LightRF")
})


test_that("OUTCOME_TYPE_MISMATCH: an algorithm for survival alone", {
  # rule: OUTCOME_TYPE_MISMATCH/algorithm-needs-survival
  d <- .only(
    validate_config(.config("AFT"), data = .balanced_data()),
    "OUTCOME_TYPE_MISMATCH"
  )
  expect_identical(d@severity, "error")
  expect_identical(d@evidence[["algorithm"]], "AFT")
})


test_that("RESAMPLE_N_ROWS: leaving out one case of a survival outcome", {
  # rule: RESAMPLE_N_ROWS/survival-leave-one-out
  d <- .only(
    validate_config(
      .config("AFT", outer_resampling_config = list(type = "LOOCV")),
      data = .survival_data(),
      outcome = .survival_outcome()
    ),
    "RESAMPLE_N_ROWS"
  )
  expect_identical(d@severity, "error")
})


test_that("MISSING_INCOMPATIBLE: a survival outcome with gaps", {
  # rule: MISSING_INCOMPATIBLE/survival-outcome-has-gaps
  dat <- .survival_data()
  dat[["days"]][[3L]] <- NA
  dat[["died"]][5:6] <- NA
  d <- .only(
    validate_config(.config("AFT"), data = dat, outcome = .survival_outcome()),
    "MISSING_INCOMPATIBLE"
  )
  expect_identical(d@evidence[["n_missing"]], 3L)
})


# %% RESAMPLE_MIN_CLASS ----
test_that("RESAMPLE_MIN_CLASS: the rarer class cannot fill every fold", {
  # rule: RESAMPLE_MIN_CLASS/fewer-cases-than-resamples
  d <- .only(
    validate_config(
      .config(outer_resampling_config = .kfold(10L)),
      data = .balanced_data(60L, minority = 4L)
    ),
    "RESAMPLE_MIN_CLASS"
  )
  expect_identical(d@severity, "error")
  expect_identical(d@evidence[["min_class"]], "yes")
  expect_identical(d@evidence[["min_class_n"]], 4L)
  expect_identical(d@evidence[["n_resamples"]], 10L)
  # The fix is a patch reducing the fold count to what the class supports.
  expect_identical(
    d@fix,
    list(list(
      op = "replace",
      path = "/outer_resampling_config/n_resamples",
      value = 4L
    ))
  )
})


test_that("RESAMPLE_MIN_CLASS offers no fix below two cases", {
  d <- .only(
    validate_config(
      .config(outer_resampling_config = .kfold(5L)),
      data = .balanced_data(40L, minority = 1L)
    ),
    "RESAMPLE_MIN_CLASS"
  )
  expect_null(d@fix)
})


test_that("RESAMPLE_MIN_CLASS covers the tuner's inner resampler too", {
  out <- validate_config(
    .config(
      tuner_config = list(type = "GridSearch", resampler_config = .kfold(10L))
    ),
    data = .balanced_data(60L, minority = 4L)
  )
  d <- .only(out, "RESAMPLE_MIN_CLASS")
  expect_identical(
    d@evidence[["resampler"]],
    "/tuner_config/resampler_config"
  )
  expect_identical(
    d@fix[[1L]][["path"]],
    "/tuner_config/resampler_config/n_resamples"
  )
})


test_that("RESAMPLE_MIN_CLASS does not apply to an unstratified bootstrap", {
  out <- validate_config(
    .config(
      outer_resampling_config = list(type = "Bootstrap", n_resamples = 10L)
    ),
    data = .balanced_data(60L, minority = 4L)
  )
  expect_length(out, 0L)
})


# %% RESAMPLE_N_ROWS ----
test_that("RESAMPLE_N_ROWS: more folds than rows", {
  # rule: RESAMPLE_N_ROWS/more-folds-than-rows
  d <- .only(
    validate_config(
      .config("GLM", outer_resampling_config = .kfold(10L)),
      data = .regression_data(6L)
    ),
    "RESAMPLE_N_ROWS"
  )
  expect_identical(d@severity, "error")
  expect_identical(d@evidence[["n_rows"]], 6L)
  expect_identical(d@evidence[["n_resamples"]], 10L)
  # Three folds of two, not six of one: repairing to the row count would only
  # trade this error for the single-case warning below.
  expect_identical(
    d@fix,
    list(list(
      op = "replace",
      path = "/outer_resampling_config/n_resamples",
      value = 3L
    ))
  )
})


test_that("RESAMPLE_N_ROWS offers no fix when no fold count would work", {
  d <- .only(
    validate_config(
      .config("GLM", outer_resampling_config = .kfold(10L)),
      data = .regression_data(3L)
    ),
    "RESAMPLE_N_ROWS"
  )
  expect_null(d@fix)
})


test_that("RESAMPLE_N_ROWS: folds that leave a single test case", {
  # rule: RESAMPLE_N_ROWS/thin-test-fold
  d <- .only(
    validate_config(
      .config("GLM", outer_resampling_config = .kfold(10L)),
      data = .regression_data(11L)
    ),
    "RESAMPLE_N_ROWS"
  )
  expect_identical(d@severity, "warning")
  expect_identical(d@evidence[["n_test"]], 1L)
  expect_null(d@fix)
})


test_that("RESAMPLE_N_ROWS: a train_p split that leaves no test cases", {
  # rule: RESAMPLE_N_ROWS/empty-split-side
  d <- .only(
    validate_config(
      .config(
        "GLM",
        outer_resampling_config = list(
          type = "StratSub",
          n_resamples = 3L,
          train_p = 0.95
        )
      ),
      data = .regression_data(10L)
    ),
    "RESAMPLE_N_ROWS"
  )
  expect_identical(d@severity, "error")
  expect_identical(d@evidence[["n_test"]], 0)
})


test_that("RESAMPLE_N_ROWS: a resampler that needs at least two rows", {
  # rule: RESAMPLE_N_ROWS/needs-two-rows
  # LOOCV and Bootstrap name no fold count and no fraction, so the row count
  # alone decides them. `remove_constants` keeps FEATURE_CONSTANT quiet: with
  # one row every column is constant, which is true and not what is under test.
  for (type in c("LOOCV", "Bootstrap")) {
    d <- .only(
      validate_config(
        .config(
          "GLM",
          preprocessor_config = list(remove_constants = TRUE),
          outer_resampling_config = list(type = type)
        ),
        data = .regression_data(1L)
      ),
      "RESAMPLE_N_ROWS"
    )
    expect_identical(d@severity, "error", info = type)
    expect_identical(d@evidence[["type"]], type)
    expect_identical(d@evidence[["n_rows"]], 1L)
    expect_null(d@fix)
  }
})


test_that("RESAMPLE_N_ROWS: a train_p split that leaves one test case", {
  # rule: RESAMPLE_N_ROWS/single-test-case
  # The warning beside the error above: the split is possible, and a score
  # computed on one case carries no information.
  d <- .only(
    validate_config(
      .config(
        "GLM",
        outer_resampling_config = list(
          type = "StratSub",
          n_resamples = 3L,
          train_p = 0.9
        )
      ),
      data = .regression_data(10L)
    ),
    "RESAMPLE_N_ROWS"
  )
  expect_identical(d@severity, "warning")
  expect_identical(d@evidence[["n_train"]], 9)
  expect_identical(d@evidence[["n_test"]], 1)
})


# %% FEATURE_CONSTANT ----
test_that("FEATURE_CONSTANT: predictors that never vary", {
  # rule: FEATURE_CONSTANT/no-preprocessor-block
  dat <- .balanced_data(40L)
  dat[["site"]] <- factor("A")
  dat[["fee"]] <- 99L
  dat <- dat[, c("x1", "x2", "site", "fee", "y")]
  d <- .only(
    validate_config(.config(outer_resampling_config = .kfold(5L)), data = dat),
    "FEATURE_CONSTANT"
  )
  expect_identical(d@severity, "warning")
  expect_identical(d@evidence[["features"]], c("site", "fee"))
  # Two operations: the block is created empty and filled by the one after it.
  # An expression language has no object constructor, so this is the spelling
  # `checks/v1` can also emit.
  expect_identical(
    d@fix,
    list(
      list(
        op = "add",
        path = "/preprocessor_config",
        value = stats::setNames(list(), character())
      ),
      list(
        op = "add",
        path = "/preprocessor_config/remove_features",
        value = list("site", "fee")
      )
    )
  )
})


test_that("FEATURE_CONSTANT patches into an existing preprocessor block", {
  # rule: FEATURE_CONSTANT/existing-preprocessor-block
  dat <- .balanced_data(40L)
  dat[["site"]] <- factor("A")
  dat <- dat[, c("x1", "x2", "site", "y")]
  d <- .only(
    validate_config(
      .config(
        preprocessor_config = list(remove_features = "x2"),
        outer_resampling_config = .kfold(5L)
      ),
      data = dat
    ),
    "FEATURE_CONSTANT"
  )
  expect_identical(
    d@fix,
    list(list(
      op = "add",
      path = "/preprocessor_config/remove_features",
      value = list("x2", "site")
    ))
  )
})


test_that("FEATURE_CONSTANT is silent when the config already removes them", {
  dat <- .balanced_data(40L)
  dat[["site"]] <- factor("A")
  dat <- dat[, c("x1", "x2", "site", "y")]
  base <- .config(outer_resampling_config = .kfold(5L))
  expect_length(
    validate_config(
      c(base, list(preprocessor_config = list(remove_constants = TRUE))),
      data = dat
    ),
    0L
  )
  expect_length(
    validate_config(
      c(base, list(preprocessor_config = list(remove_features = "site"))),
      data = dat
    ),
    0L
  )
})


test_that("FEATURE_CONSTANT ignores a constant outcome", {
  # A constant outcome is not a predictor, so it is not this check's business.
  dat <- data.frame(x1 = rnorm(20L), x2 = rnorm(20L), y = rnorm(20L))
  dat[["y"]] <- 1
  expect_false(
    "FEATURE_CONSTANT" %in%
      diagnostic_codes(validate_config(
        .config("GLM"),
        data = dat
      ))
  )
})


# %% DIM_P_GT_N ----
.wide_data <- function(n_rows = 8L, n_cols = 20L) {
  set.seed(2026L)
  dat <- as.data.frame(matrix(rnorm(n_rows * n_cols), nrow = n_rows))
  dat[["y"]] <- rnorm(n_rows)
  dat
}


test_that("DIM_P_GT_N warns only where the fit goes rank-deficient", {
  # rule: DIM_P_GT_N/encoded-rank-deficient
  # Severity is the algorithm's answer, not a judgment about wide data: an
  # unregularized least squares is rank-deficient here, a penalized one is not.
  d <- .only(validate_config(.config("GLM"), data = .wide_data()), "DIM_P_GT_N")
  expect_identical(d@severity, "warning")
  expect_identical(d@evidence[["encoded_p"]], 20L)
  expect_identical(d@evidence[["effective_p"]], 20L)
  expect_identical(d@evidence[["n_rows"]], 8L)
  expect_false(d@evidence[["algorithm_handles_p_gt_n"]])
  expect_null(d@fix)
})


test_that("DIM_P_GT_N is a note for an algorithm built for this regime", {
  # rule: DIM_P_GT_N/encoded-algorithm-fits
  for (algorithm in c("GLMNET", "HAL", "SPLS", "Ranger", "LightGBM")) {
    d <- .only(
      validate_config(.config(algorithm), data = .wide_data()),
      "DIM_P_GT_N"
    )
    expect_identical(d@severity, "note", info = algorithm)
    expect_true(d@evidence[["algorithm_handles_p_gt_n"]], info = algorithm)
  }
})


test_that("DIM_P_GT_N is a note where the answer is not the algorithm's", {
  # A stacked ensemble fits in this regime if its base learners do, so the
  # trait is NA and the finding records the shape without asserting harm.
  d <- .only(
    validate_config(.config("SuperLearner"), data = .wide_data()),
    "DIM_P_GT_N"
  )
  expect_identical(d@severity, "note")
})


test_that("DIM_P_GT_N counts what the learner sees, not the raw width", {
  # `train()` applies `decomposition_config` before fitting, so a pipeline that
  # extracts 3 components hands the learner 3 features however wide the data is.
  # Reporting 20 here would state a number the model never sees.
  expect_length(
    validate_config(
      .config(
        "GLM",
        decomposition_config = list(
          algorithm = "PCA",
          k = 3L
        )
      ),
      data = .wide_data()
    ),
    0L
  )
})


test_that("DIM_P_GT_N reports the component count when it still exceeds rows", {
  # rule: DIM_P_GT_N/components-rank-deficient
  d <- .only(
    validate_config(
      .config(
        "GLM",
        decomposition_config = list(
          algorithm = "PCA",
          k = 20L
        )
      ),
      data = .wide_data()
    ),
    "DIM_P_GT_N"
  )
  expect_identical(d@severity, "warning")
  expect_identical(d@evidence[["effective_p"]], 20L)
  expect_identical(d@evidence[["decomposition"]], "PCA")
  expect_identical(d@evidence[["decomposition_k"]], 20L)
  expect_match(d@message, "PCA extracts 20 components", fixed = TRUE)
})


test_that("DIM_P_GT_N is a note when a decomposition feeds an algorithm that fits", {
  # rule: DIM_P_GT_N/components-algorithm-fits
  d <- .only(
    validate_config(
      .config(
        "GLMNET",
        decomposition_config = list(
          algorithm = "PCA",
          k = 20L
        )
      ),
      data = .wide_data()
    ),
    "DIM_P_GT_N"
  )
  expect_identical(d@severity, "note")
  expect_identical(d@evidence[["decomposition_k"]], 20L)
  expect_identical(d@evidence[["algorithm"]], "GLMNET")
})


test_that("DIM_P_GT_N reports the width with no algorithm to judge it", {
  # rule: DIM_P_GT_N/encoded-no-algorithm
  # A config that names no algorithm still says something about the shape of
  # the data, and there is nothing to assert harm about: a note.
  d <- .only(
    validate_config(
      list(
        `$schema` = "https://schema.rtemis.org/preprocessor/r/v1/schema.json",
        scale = TRUE
      ),
      data = .wide_data()
    ),
    "DIM_P_GT_N"
  )
  expect_identical(d@severity, "note")
  expect_true(is.na(d@evidence[["algorithm"]]))
  expect_null(d@evidence[["decomposition"]])
  # Every column is a feature: with no outcome designated, calling the last one
  # an outcome would drop it from the count.
  expect_identical(d@evidence[["n_features"]], 21L)
})


test_that("DIM_P_GT_N reports a component count with no algorithm to judge it", {
  # rule: DIM_P_GT_N/components-no-algorithm
  d <- .only(
    validate_config(
      list(
        `$schema` = "https://schema.rtemis.org/decompose/r/v1/schema.json",
        decomposition_config = list(
          algorithm = "PCA",
          k = 20L
        )
      ),
      data = .wide_data()
    ),
    "DIM_P_GT_N"
  )
  expect_identical(d@severity, "note")
  expect_identical(d@evidence[["decomposition"]], "PCA")
  expect_true(is.na(d@evidence[["algorithm"]]))
})


test_that("DIM_P_GT_N counts a factor once per level", {
  # Six rows, one numeric predictor and one 6-level factor: 1 + 6 = 7 encoded
  # columns from two predictors, which is what a schema cannot see.
  set.seed(2026L)
  dat <- data.frame(
    x1 = rnorm(6L),
    site = factor(letters[1:6]),
    y = rnorm(6L)
  )
  d <- .only(validate_config(.config("GLM"), data = dat), "DIM_P_GT_N")
  expect_identical(d@evidence[["n_features"]], 2L)
  expect_identical(d@evidence[["encoded_p"]], 7L)
  expect_identical(d@evidence[["categorical_features"]], "site")
})


test_that("DIM_P_GT_N is silent when the encoded width fits", {
  set.seed(2026L)
  dat <- data.frame(
    x1 = rnorm(20L),
    site = factor(rep(letters[1:4], 5L)),
    y = rnorm(20L)
  )
  expect_length(validate_config(.config("GLM"), data = dat), 0L)
})


# %% MISSING_INCOMPATIBLE ----
test_that("MISSING_INCOMPATIBLE: gaps reach an algorithm that refuses them", {
  # rule: MISSING_INCOMPATIBLE/algorithm-refuses-gaps
  dat <- .balanced_data(40L)
  dat[["x1"]][1:3] <- NA
  d <- .only(
    validate_config(
      .config("GLM", outer_resampling_config = .kfold(5L)),
      data = dat
    ),
    "MISSING_INCOMPATIBLE"
  )
  expect_identical(d@severity, "error")
  expect_identical(d@evidence[["algorithm"]], "GLM")
  expect_false(d@evidence[["algorithm_allows_missing"]])
  expect_identical(d@evidence[["n_missing"]], 3L)
})


test_that("MISSING_INCOMPATIBLE is silent for an algorithm that takes gaps", {
  dat <- .balanced_data(40L)
  dat[["x1"]][1:3] <- NA
  expect_length(
    validate_config(
      .config("LightGBM", outer_resampling_config = .kfold(5L)),
      data = dat
    ),
    0L
  )
})


test_that("MISSING_INCOMPATIBLE warns where the algorithm cannot answer", {
  # rule: MISSING_INCOMPATIBLE/tolerance-unknown
  # A meta learner accepts whatever its base learners accept, so the trait is
  # NA and the finding says gaps survive without claiming they are fatal.
  dat <- .balanced_data(40L)
  dat[["x1"]][1:3] <- NA
  d <- .only(
    validate_config(
      .config("SuperLearner", outer_resampling_config = .kfold(5L)),
      data = dat
    ),
    "MISSING_INCOMPATIBLE"
  )
  expect_identical(d@severity, "warning")
})


test_that("MISSING_INCOMPATIBLE: a gap in the outcome, which nothing removes", {
  # rule: MISSING_INCOMPATIBLE/outcome-has-gaps
  dat <- .balanced_data(40L)
  dat[["y"]][1L] <- NA
  out <- validate_config(
    .config("GLM", preprocessor_config = list(impute = TRUE)),
    data = dat
  )
  d <- .only(out, "MISSING_INCOMPATIBLE")
  expect_identical(d@severity, "error")
  expect_identical(d@evidence[["outcome"]], "y")
  expect_identical(d@evidence[["n_missing"]], 1L)
})


test_that("MISSING_INCOMPATIBLE: complete_cases leaves nothing to train on", {
  # rule: MISSING_INCOMPATIBLE/complete-cases-leaves-nothing
  # A standalone preprocessor: `complete_cases` is not a setting a supervised
  # config carries.
  set.seed(2026L)
  dat <- data.frame(x1 = rnorm(10L), x2 = rnorm(10L), y = rnorm(10L))
  dat[["x1"]][1:5] <- NA
  dat[["x2"]][6:10] <- NA
  d <- .only(
    validate_config(
      list(
        `$schema` = "https://schema.rtemis.org/preprocessor/r/v1/schema.json",
        complete_cases = TRUE
      ),
      data = dat
    ),
    "MISSING_INCOMPATIBLE"
  )
  expect_identical(d@severity, "error")
  expect_identical(d@evidence[["n_complete"]], 0L)
})


test_that("MISSING_INCOMPATIBLE: imputation has nothing to learn from", {
  # rule: MISSING_INCOMPATIBLE/nothing-to-impute-from
  set.seed(2026L)
  dat <- data.frame(x1 = rnorm(20L), x2 = NA_real_, y = rnorm(20L))
  out <- validate_config(
    .config("GLM", preprocessor_config = list(impute = TRUE)),
    data = dat
  )
  # An entirely missing column is two things at once, and both findings are
  # correct: nothing to impute from, and nothing that varies.
  expect_setequal(
    diagnostic_codes(out),
    c("FEATURE_CONSTANT", "MISSING_INCOMPATIBLE")
  )
  d <- .finding(out, "MISSING_INCOMPATIBLE")
  expect_identical(d@severity, "error")
  expect_identical(d@evidence[["features"]], "x2")
})


test_that("MISSING_INCOMPATIBLE is silent when imputation resolves the gaps", {
  dat <- .balanced_data(40L)
  dat[["x1"]][1:3] <- NA
  expect_length(
    validate_config(
      .config("GLM", preprocessor_config = list(impute = TRUE)),
      data = dat
    ),
    0L
  )
})


# %% Applying a fix ----
# The property that makes `fix` worth carrying: applying it clears the finding
# it came from. Checked through a JSON round trip, because that is the path a
# client takes -- the patch is serialized, applied to the config document, and
# the result read back -- and it is where a scalar that should have stayed an
# array would show up.

# Enough of RFC 6902 for the operations `validate_config()` emits: `add` and
# `replace`, at a top-level or a one-level-nested pointer. Not a general
# implementation; a client uses its language's own.
.apply_patch <- function(config, patch) {
  for (op in patch) {
    expect_true(op[["op"]] %in% c("add", "replace"))
    keys <- strsplit(sub("^/", "", op[["path"]]), "/", fixed = TRUE)[[1L]]
    expect_lte(length(keys), 2L)
    if (length(keys) == 1L) {
      config[[keys[[1L]]]] <- op[["value"]]
    } else {
      config[[keys[[1L]]]][[keys[[2L]]]] <- op[["value"]]
    }
  }
  config
}

# Serialize a config the way a client would, and read it back. `auto_unbox`
# leaves a one-element *list* as an array, which is why a patch's list-valued
# `value` is built with `as.list()`.
.round_trip <- function(config) {
  jsonlite::fromJSON(
    jsonlite::toJSON(config, auto_unbox = TRUE, null = "null"),
    simplifyVector = TRUE,
    simplifyDataFrame = FALSE,
    simplifyMatrix = FALSE
  )
}

.apply_all_fixes <- function(config, diags) {
  patch <- unlist(
    lapply(seq_len(length(diags)), function(i) diags[[i]]@fix),
    recursive = FALSE
  )
  .round_trip(.apply_patch(config, patch))
}


test_that("the RESAMPLE_MIN_CLASS fix clears the finding", {
  dat <- .balanced_data(60L, minority = 4L)
  config <- .config(outer_resampling_config = .kfold(10L))
  out <- validate_config(config, data = dat)
  expect_identical(diagnostic_codes(out), "RESAMPLE_MIN_CLASS")
  expect_length(validate_config(.apply_all_fixes(config, out), data = dat), 0L)
})


test_that("the RESAMPLE_N_ROWS fix clears the finding", {
  dat <- .regression_data(6L)
  config <- .config("GLM", outer_resampling_config = .kfold(10L))
  out <- validate_config(config, data = dat)
  expect_identical(diagnostic_codes(out), "RESAMPLE_N_ROWS")
  expect_length(validate_config(.apply_all_fixes(config, out), data = dat), 0L)
})


test_that("the FEATURE_CONSTANT fix clears the finding, block or no block", {
  dat <- .balanced_data(40L)
  dat[["site"]] <- factor("A")
  dat <- dat[, c("x1", "x2", "site", "y")]

  # No preprocessor block: the patch creates one.
  config <- .config(outer_resampling_config = .kfold(5L))
  out <- validate_config(config, data = dat)
  expect_identical(diagnostic_codes(out), "FEATURE_CONSTANT")
  expect_length(validate_config(.apply_all_fixes(config, out), data = dat), 0L)

  # An existing block, with a list the patch must not discard.
  config2 <- .config(
    preprocessor_config = list(remove_features = "x2"),
    outer_resampling_config = .kfold(5L)
  )
  out2 <- validate_config(config2, data = dat)
  fixed2 <- .apply_all_fixes(config2, out2)
  expect_length(validate_config(fixed2, data = dat), 0L)
  expect_setequal(
    fixed2[["preprocessor_config"]][["remove_features"]],
    c("x2", "site")
  )
})


test_that("several fixes apply together", {
  dat <- .balanced_data(60L, minority = 4L)
  dat[["site"]] <- factor("A")
  dat <- dat[, c("x1", "x2", "site", "y")]
  config <- .config(outer_resampling_config = .kfold(10L))
  out <- validate_config(config, data = dat)
  expect_setequal(
    diagnostic_codes(out),
    c("RESAMPLE_MIN_CLASS", "FEATURE_CONSTANT")
  )
  expect_length(validate_config(.apply_all_fixes(config, out), data = dat), 0L)
})


# %% Corpus coverage ----
test_that("every code has a fixture", {
  # Read from the test file itself: a code added to the vocabulary without a
  # fixture fails here, so the corpus cannot silently fall behind.
  src <- readLines(test_path("test_ValidateConfigFixtures.R"))
  covered <- DIAGNOSTIC_CODES[vapply(
    DIAGNOSTIC_CODES,
    function(code) {
      any(grepl(paste0("# %% ", code, " ----"), src, fixed = TRUE))
    },
    logical(1L)
  )]
  # SCHEMA_INVALID's fixtures are the schema half, in test_ValidateConfig.R.
  expect_setequal(covered, setdiff(DIAGNOSTIC_CODES, "SCHEMA_INVALID"))
})


test_that("a config with no outcome treats every column as a feature", {
  # A decomposition models every column jointly, so calling the last one an
  # outcome would drop it from the feature checks. `site` is last and constant;
  # a supervised config would let it through as the outcome, this must not.
  dat <- .balanced_data(40L)
  dat[["site"]] <- factor("A")
  out <- validate_config(
    list(
      `$schema` = "https://schema.rtemis.org/decomposition/r/v1/schema.json",
      algorithm = "PCA",
      k = 2L
    ),
    data = dat
  )
  d <- .only(out, "FEATURE_CONSTANT")
  expect_identical(d@evidence[["features"]], "site")
})


test_that("an explicit outcome applies whatever the config is for", {
  dat <- .balanced_data(40L)
  out <- validate_config(
    list(
      `$schema` = "https://schema.rtemis.org/preprocessor/r/v1/schema.json",
      remove_constants = FALSE
    ),
    data = dat,
    outcome = "nope"
  )
  expect_identical(diagnostic_codes(out), "OUTCOME_MISSING")
})


test_that("the data checks run on a preprocessor config too", {
  # A plan step is not always a supervised config. A standalone preprocessor
  # carries the parts the missingness and constant checks read, and gets them.
  dat <- .balanced_data(40L)
  dat[["site"]] <- factor("A")
  out <- validate_config(
    list(
      `$schema` = "https://schema.rtemis.org/preprocessor/r/v1/schema.json",
      remove_constants = FALSE
    ),
    data = dat[, c("x1", "x2", "site", "y")]
  )
  expect_true("FEATURE_CONSTANT" %in% diagnostic_codes(out))
})


test_that("validate_config() stamps the step onto every data finding", {
  dat <- .balanced_data(40L)
  dat[["site"]] <- factor("A")
  out <- validate_config(
    .config(outer_resampling_config = .kfold(5L)),
    data = dat[, c("x1", "x2", "site", "y")],
    step = 2L
  )
  expect_true(all(vapply(
    seq_len(length(out)),
    function(i) identical(out[[i]]@step, 2L),
    logical(1L)
  )))
})


# %% Preprocessing thresholds ----
# `remove_features_thres` / `remove_cases_thres` drop what is missing above a
# threshold. `preprocess()` supports both, and there they are simulated exactly.
# A supervised config declares neither: a learned column drop would give each
# resample a different feature set, and a case drop cannot be replayed at
# predict time.

.thin_column_data <- function(n = 60L, n_missing = 54L) {
  set.seed(2026L)
  dat <- data.frame(x1 = rnorm(n), x2 = rnorm(n), y = rnorm(n))
  dat[["x1"]][seq_len(n_missing)] <- NA
  dat
}


test_that("a threshold that drops the gappy feature clears it for preprocess()", {
  # The same config as a standalone preprocessor: here the step does run, and
  # `missing_after_preprocessing()` simulates it exactly.
  expect_length(
    validate_config(
      list(
        `$schema` = "https://schema.rtemis.org/preprocessor/r/v1/schema.json",
        remove_features_thres = 0.5
      ),
      data = .thin_column_data()
    ),
    0L
  )
})


test_that("a threshold too high to drop it does not clear the finding", {
  d <- .only(
    validate_config(
      list(
        `$schema` = "https://schema.rtemis.org/preprocessor/r/v1/schema.json",
        remove_features_thres = 0.95
      ),
      data = .thin_column_data()
    ),
    "MISSING_INCOMPATIBLE"
  )
  # A warning, not an error: a preprocessor config names no algorithm, so
  # whether the surviving gaps are fatal is not knowable from it.
  expect_identical(d@severity, "warning")
  expect_identical(d@evidence[["n_missing"]], 54L)
})


test_that("remove_cases_thres is simulated at the column count", {
  # `preprocess()` drops a case when its missing fraction reaches the
  # threshold, and does it before the feature step. A standalone preprocessor
  # designates no outcome, so every column counts toward the fraction: each
  # incomplete case here is missing 1 of 3, or 0.33.
  set.seed(2026L)
  dat <- data.frame(x1 = rnorm(20L), x2 = rnorm(20L), y = rnorm(20L))
  dat[["x1"]][1:3] <- NA
  pp <- function(thres) {
    list(
      `$schema` = "https://schema.rtemis.org/preprocessor/r/v1/schema.json",
      remove_cases_thres = thres
    )
  }
  expect_length(validate_config(pp(0.3), data = dat), 0L)
  expect_identical(
    diagnostic_codes(validate_config(pp(0.5), data = dat)),
    "MISSING_INCOMPATIBLE"
  )
})


# %% Operations a supervised config cannot express ----
# The type carries the rule: a supervised document naming one of these does not
# reconstruct, so the finding is `SCHEMA_INVALID` and there is nothing left for
# a data check to say. They remain valid for a standalone preprocessor.

test_that("the excluded operations stay valid for a standalone preprocessor", {
  # `preprocess()` supports every one of them; only a run that fits one cannot.
  for (cfg in list(
    list(remove_duplicates = TRUE),
    list(complete_cases = TRUE)
  )) {
    expect_length(
      validate_config(
        c(
          list(
            `$schema` = "https://schema.rtemis.org/preprocessor/r/v1/schema.json"
          ),
          cfg
        ),
        data = .balanced_data(40L)
      ),
      0L
    )
  }
})


test_that("named remove_features and remove_constants stay allowed", {
  dat <- .balanced_data(40L)
  dat[["site"]] <- factor("A")
  dat <- dat[, c("x1", "x2", "site", "y")]
  for (cfg in list(
    list(remove_features = "site"),
    list(remove_constants = TRUE)
  )) {
    expect_length(
      validate_config(.config("GLM", preprocessor_config = cfg), data = dat),
      0L
    )
  }
})


test_that("a gap only in the outcome is reported once, not twice", {
  # Both the outcome rule and the reaches-the-learner rule carry this code; the
  # second must not fire, since no *feature* gap reaches anything.
  dat <- .balanced_data(40L)
  dat[["y"]][1L] <- NA
  out <- validate_config(.config("GLM"), data = dat)
  expect_identical(diagnostic_codes(out), "MISSING_INCOMPATIBLE")
  expect_identical(out[[1L]]@evidence[["outcome"]], "y")
})


# %% FEATURE_TYPE_UNSUPPORTED ----
test_that("FEATURE_TYPE_UNSUPPORTED: predictors train() cannot read", {
  # rule: FEATURE_TYPE_UNSUPPORTED/not-numeric-or-factor
  # `character2factor = FALSE` so the string column is reported alongside the
  # date one. A date is unusable whatever the config says; a string is only
  # unusable when the config declines to convert it, which the fixture below
  # separates.
  set.seed(2026L)
  n <- 40L
  dat <- data.frame(
    x1 = rnorm(n),
    site = sample(c("a", "b"), n, TRUE),
    when = Sys.Date() + seq_len(n),
    y = rnorm(n)
  )
  d <- .only(
    validate_config(.config("GLM", character2factor = FALSE), data = dat),
    "FEATURE_TYPE_UNSUPPORTED"
  )
  expect_identical(d@severity, "error")
  expect_identical(d@evidence[["features"]], c("site", "when"))
  expect_identical(d@evidence[["dtypes"]], c("string", "temporal"))
  # Converting a column changes the data, not the config, so there is no patch.
  expect_null(d@fix)
})


test_that("a column the config excludes is not a predictor", {
  # The checks describe the *run*, not the table. A config that names its
  # predictors excludes the rest, so a date column left out of `features` is
  # not something the model will read and must not be reported as one.
  #
  # Found in rtemislive: the assistant proposed two numeric predictors and was
  # told a date column it had never listed was unusable. It worked around the
  # finding rather than trusting it, which is the cost of a validator that is
  # wrong once -- "the findings are authoritative" stops being true.
  set.seed(2026L)
  n <- 40L
  dat <- data.frame(
    x1 = rnorm(n),
    x2 = rnorm(n),
    when = Sys.Date() + seq_len(n),
    y = rnorm(n)
  )
  named <- validate_config(
    .config("GLM", features = c("x1", "x2")),
    data = dat
  )
  expect_length(named@diagnostics, 0L)

  # Unnamed, the convention still applies and the date is still a predictor.
  unnamed <- .only(
    validate_config(.config("GLM"), data = dat),
    "FEATURE_TYPE_UNSUPPORTED"
  )
  expect_identical(unnamed@evidence[["features"]], "when")
})


test_that("an unsupervised config's features decide what the run reads", {
  # The same claim as above for a clustering or decomposition run, whose
  # columns are named inside the algorithm's own config rather than at the top
  # level. Reading only the top level made every column a feature of the run:
  # a clustering plan naming 122 numeric columns came back with
  # FEATURE_TYPE_UNSUPPORTED for the date column it had left out, and the
  # assistant, told to trust the findings, spent the session arguing with one.
  set.seed(2026L)
  n <- 40L
  dat <- data.frame(
    x1 = rnorm(n),
    x2 = rnorm(n),
    when = Sys.Date() + seq_len(n),
    site = sample(c("a", "b"), n, TRUE)
  )
  for (config in list(
    .cluster_config(features = c("x1", "x2")),
    .decompose_config(features = c("x1", "x2"))
  )) {
    expect_length(validate_config(config, data = dat)@diagnostics, 0L)
  }

  # Unset means every *numeric* column, which is what `cluster()` and
  # `decomp()` resolve it to and what the published schemas say -- so the date
  # and the string are not features of the run either.
  for (config in list(.cluster_config(), .decompose_config())) {
    expect_length(validate_config(config, data = dat)@diagnostics, 0L)
  }

  # Named explicitly, a column the backend cannot read is still reported: the
  # run would fail on it, and nothing else says so.
  d <- .only(
    validate_config(.cluster_config(features = c("x1", "when")), data = dat),
    "FEATURE_TYPE_UNSUPPORTED"
  )
  expect_identical(d@evidence[["features"]], "when")
  expect_identical(d@evidence[["dtypes"]], "temporal")
})


test_that("a supervised run's decomposition step is not its predictor list", {
  # `decomposition_config.features` names the columns that step decomposes,
  # which is not the same question as which columns the model reads. Pinned so
  # that the unsupervised lookup above cannot start answering it.
  set.seed(2026L)
  n <- 40L
  dat <- data.frame(
    x1 = rnorm(n),
    x2 = rnorm(n),
    when = Sys.Date() + seq_len(n),
    y = rnorm(n)
  )
  d <- .only(
    validate_config(
      .config(
        "GLM",
        decomposition_config = list(algorithm = "PCA", features = c("x1", "x2"))
      ),
      data = dat
    ),
    "FEATURE_TYPE_UNSUPPORTED"
  )
  expect_identical(d@evidence[["features"]], "when")
})


test_that("a date predictor is unusable whatever the config reads", {
  # `character2factor` converts strings, not dates, so the conversion narrows
  # the finding rather than clearing it. Pinned so that "the config can rescue a
  # bad predictor" does not become the reading.
  set.seed(2026L)
  n <- 40L
  dat <- data.frame(
    x1 = rnorm(n),
    site = sample(c("a", "b"), n, TRUE),
    when = Sys.Date() + seq_len(n),
    y = rnorm(n)
  )
  d <- .only(
    validate_config(.config("GLM"), data = dat),
    "FEATURE_TYPE_UNSUPPORTED"
  )
  expect_identical(d@evidence[["features"]], "when")
  expect_identical(d@evidence[["dtypes"]], "temporal")
})


test_that("FEATURE_TYPE_UNSUPPORTED fires despite the preprocessor's character2factor", {
  # Two settings share a name and only one of them rescues this column.
  #
  # `SuperConfigPaths@character2factor` is a *reading* convention, applied when the
  # file is parsed, before any check -- so it is held FALSE here. The
  # preprocessor's own `character2factor` is a fitted step, run per fold inside
  # resampling, and `check_supervised()` has already aborted by then. Pinned
  # because the check would otherwise look over-strict, and because the two
  # settings are easy to mistake for each other.
  set.seed(2026L)
  dat <- data.frame(
    x1 = rnorm(40L),
    site = sample(c("a", "b"), 40L, TRUE),
    y = rnorm(40L)
  )
  expect_identical(
    diagnostic_codes(validate_config(
      .config(
        "GLM",
        character2factor = FALSE,
        preprocessor_config = list(character2factor = TRUE)
      ),
      data = dat
    )),
    "FEATURE_TYPE_UNSUPPORTED"
  )
  expect_error(
    train(
      dat,
      hyperparameters = setup_GLM(),
      preprocessor_config = setup_SupervisedPreprocessor(
        character2factor = TRUE
      ),
      verbosity = 0L
    ),
    "neither numeric nor a factor"
  )
})


test_that("train() names each unsupported predictor, its class, and the conversion", {
  dat <- data.frame(
    a = rnorm(40L),
    flag = rep(c(TRUE, FALSE), 20L),
    y = rnorm(40L)
  )
  err <- expect_error(
    train(dat, hyperparameters = setup_GLM(), verbosity = 0L),
    class = "rtemis_data_error"
  )
  expect_match(conditionMessage(err), "`flag` (logical)", fixed = TRUE)
  expect_match(conditionMessage(err), "as.integer()", fixed = TRUE)
})


test_that("FEATURE_TYPE_UNSUPPORTED is silent on numeric and factor predictors", {
  set.seed(2026L)
  dat <- data.frame(
    x1 = rnorm(40L),
    x2 = 1:40,
    site = factor(sample(c("a", "b"), 40L, TRUE)),
    y = rnorm(40L)
  )
  expect_length(validate_config(.config("GLM"), data = dat), 0L)
})


# %% Reading the profile, not the data ----
# Every check but one reads a `DataProfile`, which is what lets the same rule
# run outside R. These pin that boundary: the evidence speaks the profile's
# vocabulary, and the one exception is named.

test_that("evidence reports profile dtypes, not R class names", {
  set.seed(2026L)
  dat <- data.frame(
    x1 = rnorm(20L),
    when = Sys.Date() + seq_len(20L),
    y = rnorm(20L)
  )
  d <- .only(
    validate_config(.config("GLM"), data = dat),
    "FEATURE_TYPE_UNSUPPORTED"
  )
  # "temporal", not "Date": the token a polars reader produces for the same
  # column, so a rule written against it means one thing in both.
  expect_identical(d@evidence[["dtypes"]], "temporal")
  expect_true(all(d@evidence[["dtypes"]] %in% PROFILE_DTYPES))
})


test_that("an outcome with more levels than the profile carries is reported", {
  # rule: RESAMPLE_MIN_CLASS/levels-not-carried
  # `PROFILE_MAX_LEVELS` omits the counts, so the class-balance check cannot
  # run. It says so rather than passing: a silent skip is indistinguishable
  # from a clean result.
  n <- PROFILE_MAX_LEVELS + 1L
  set.seed(2026L)
  dat <- data.frame(x1 = rnorm(n), y = factor(seq_len(n)))
  d <- .only(
    validate_config(
      .config(outer_resampling_config = .kfold(5L)),
      data = dat
    ),
    "RESAMPLE_MIN_CLASS"
  )
  expect_identical(d@severity, "note")
  expect_identical(d@evidence[["n_levels"]], n)
  expect_identical(d@evidence[["max_levels"]], PROFILE_MAX_LEVELS)
  expect_match(d@message, "was not checked", fixed = TRUE)
})


test_that("FEATURE_CONSTANT over the profile reproduces is_constant()", {
  # The two spellings must agree for both settings of
  # `remove_constants_skip_missing`, since the profile has no values to compare.
  set.seed(2026L)
  dat <- data.frame(
    varies = rnorm(6L),
    repeated = rep(1, 6L),
    repeated_with_gap = c(1, 1, 1, 1, 1, NA),
    all_missing = rep(NA_real_, 6L),
    y = rnorm(6L)
  )
  features <- c("varies", "repeated", "repeated_with_gap", "all_missing")
  for (skip in c(TRUE, FALSE)) {
    expected <- features[vapply(
      features,
      function(nm) is_constant(dat[[nm]], skip_missing = skip),
      logical(1L)
    )]
    out <- validate_config(
      .config(
        "LightGBM",
        preprocessor_config = list(remove_constants_skip_missing = skip)
      ),
      data = dat
    )
    found <- .finding(out, "FEATURE_CONSTANT")@evidence[["features"]]
    expect_setequal(found, expected)
  }
})

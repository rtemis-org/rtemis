# benchmark_calibrators.R
# ::rtemis::
# 2026- EDG rtemis.org

# Compares isotonic regression with logistic calibration on public data sets, by
# the number of calibration cases. `ISOTONIC_MIN_CASES`, the number of cases
# from which `calibrate()` uses isotonic regression by default, comes from this
# comparison.
#
# Each split of a data set gives 2,000 training cases, nested calibration sets
# of 40 to 5,000 cases, and up to 20,000 evaluation cases, with no case in two of
# them. The base models are calibrated on their predictions of the calibration
# cases and assessed on the evaluation cases. A base model that predicts one
# value for every case holds no information on calibrators and is left out.
#
# Run with: Rscript data-raw/benchmark_calibrators.R <directory> [splits] [ids]
#   directory  Keeps the downloaded data sets and one table of results for each.
#              A data set with a table is not run again.
#   splits     Number of splits of each data set, 20 by default.
#   ids        OpenML ids separated by commas, all of `DATA_SETS` by default.
# The full run takes about an hour in one process. Processes with different
# `ids` and one directory share the work; a last call without `ids` prints the
# comparison of all tables.

suppressMessages(devtools::load_all(quiet = TRUE))
suppressMessages(library(data.table))
setDTthreads(1L)

# Binary outcome, more than 12,000 cases.
DATA_SETS <- c(
  179L,
  821L,
  846L,
  977L,
  1040L,
  1046L,
  1120L,
  1217L,
  1461L,
  1486L,
  23512L,
  41150L,
  42477L,
  43439L,
  43890L,
  43903L,
  45060L,
  45547L,
  45558L,
  46841L,
  46920L
)
N_TRAINING <- 2000L
CALIBRATION_SIZES <- c(40L, 100L, 200L, 500L, 1000L, 2000L, 5000L)
MAX_EVALUATION <- 20000L
MAX_LEVELS <- 30L
MODELS <- list(
  GLMNET = function() setup_GLMNET(lambda = 0.001),
  CART = function() setup_CART(),
  Ranger = function() setup_Ranger(num_trees = 200L),
  LightGBM = function() setup_LightGBM(force_nrounds = 100L)
)
CALIBRATORS <- list(
  Isotonic = setup_Isotonic,
  LogisticCalibration = setup_LogisticCalibration
)

arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) == 0L) {
  stop("The first argument must be a directory for the data and the results.")
}
directory <- arguments[[1L]]
n_splits <- if (length(arguments) > 1L) as.integer(arguments[[2L]]) else 20L
ids <- if (length(arguments) > 2L) {
  as.integer(strsplit(arguments[[3L]], ",", fixed = TRUE)[[1L]])
} else {
  DATA_SETS
}
dir.create(directory, showWarnings = FALSE, recursive = TRUE)


# %% Data ----

# Predictors `x1`, `x2`, ... and the outcome `y`, whose second level "pos" is the
# rarer class. Predictors with missing values, one value, or more than
# `MAX_LEVELS` levels are dropped.
read_data_set <- function(id) {
  description_file <- file.path(directory, paste0(id, ".json"))
  data_file <- file.path(directory, paste0(id, ".parquet"))
  if (!file.exists(description_file)) {
    url <- sprintf("https://www.openml.org/api/v1/json/data/%d", id)
    download.file(url, description_file, quiet = TRUE)
  }
  description <- jsonlite::fromJSON(description_file)[["data_set_description"]]
  if (!file.exists(data_file)) {
    download.file(
      description[["parquet_url"]],
      data_file,
      quiet = TRUE,
      mode = "wb"
    )
  }
  dat <- as.data.frame(arrow::read_parquet(data_file))
  target <- description[["default_target_attribute"]]
  y <- factor(as.character(dat[[target]]))
  dropped <- c(
    target,
    description[["ignore_attribute"]],
    description[["row_id_attribute"]]
  )
  x <- lapply(dat[setdiff(names(dat), dropped)], function(v) {
    if (is.numeric(v)) as.numeric(v) else factor(as.character(v))
  })
  usable <- vapply(x, FUN.VALUE = logical(1L), function(v) {
    n_values <- length(unique(v))
    !anyNA(v) && n_values > 1L && (is.numeric(v) || n_values <= MAX_LEVELS)
  })
  x <- as.data.frame(x[usable])
  names(x) <- paste0("x", seq_along(x), "_")
  if (mean(y == levels(y)[[2L]]) > 0.5) {
    y <- factor(y, levels = rev(levels(y)))
  }
  levels(y) <- c("neg", "pos")
  data.frame(x, y = y)
}


# Factors keep the levels of the training cases, and a case with another level
# takes the first of them. Predictors constant in the training cases are dropped.
fit_levels <- function(dat, training) {
  for (v in setdiff(names(which(vapply(dat, is.factor, TRUE))), "y")) {
    present <- levels(droplevels(dat[[v]][training]))
    values <- as.character(dat[[v]])
    values[!values %in% present] <- present[[1L]]
    dat[[v]] <- factor(values, levels = present)
  }
  varies <- vapply(dat[training, ], function(v) length(unique(v)) > 1L, TRUE)
  dat[varies]
}


# %% Metrics ----

brier <- function(p, y) mean((p - y)^2)


log_loss <- function(p, y) {
  # A probability of exactly 0 or 1 makes the log loss infinite.
  p <- pmin(pmax(p, 1e-15), 1 - 1e-15)
  -mean(y * log(p) + (1 - y) * log1p(-p))
}


# %% Run ----

run_split <- function(dat, seed) {
  set.seed(seed)
  cases <- sample(nrow(dat))
  training <- cases[seq_len(N_TRAINING)]
  calibration <- cases[N_TRAINING + seq_len(max(CALIBRATION_SIZES))]
  evaluation <- setdiff(cases, c(training, calibration))
  evaluation <- evaluation[seq_len(min(length(evaluation), MAX_EVALUATION))]
  dat <- fit_levels(dat, training)
  observed <- as.integer(dat[["y"]][evaluation] == "pos")
  probability <- function(model, rows) {
    positive_prob(predict(model, features(dat[rows, ]), verbosity = 0L))
  }

  rbindlist(lapply(names(MODELS), function(model_name) {
    model <- train(
      dat[training, ],
      hyperparameters = MODELS[[model_name]](),
      execution_config = setup_SerialExecution(),
      verbosity = 0L
    )
    p_calibration <- probability(model, calibration)
    p_evaluation <- probability(model, evaluation)
    if (length(unique(p_evaluation)) == 1L) {
      return(NULL)
    }
    rbindlist(lapply(CALIBRATION_SIZES, function(n) {
      labels <- dat[["y"]][calibration[seq_len(n)]]
      if (length(unique(labels)) < 2L) {
        return(NULL)
      }
      rbindlist(lapply(names(CALIBRATORS), function(calibrator) {
        fit <- train(
          data.table(
            predicted_probabilities = p_calibration[seq_len(n)],
            true_labels = labels
          ),
          hyperparameters = CALIBRATORS[[calibrator]](),
          execution_config = setup_SerialExecution(),
          verbosity = 0L
        )
        p <- positive_prob(predict(
          fit,
          data.table(predicted_probabilities = p_evaluation),
          verbosity = 0L
        ))
        data.table(
          model = model_name,
          n = n,
          calibrator = calibrator,
          brier = brier(p, observed),
          log_loss = log_loss(p, observed)
        )
      }))
    }))
  }))
}


result_file <- function(id) file.path(directory, paste0("results_", id, ".csv"))

for (id in ids) {
  if (!file.exists(result_file(id))) {
    dat <- read_data_set(id)
    results <- rbindlist(
      lapply(seq_len(n_splits), function(i) {
        run_split(dat, seed = 1000L * i + id %% 1000L)
      }),
      idcol = "split"
    )
    set(results, j = "id", value = id)
    fwrite(results, result_file(id))
    cat("Data set", id, "done\n")
  }
}


# %% Comparison ----

# Mean over the data sets of the difference logistic - isotonic, which is
# averaged over splits and then over models within each data set. Negative
# values favor logistic calibration. The interval is a 95% bootstrap interval
# over data sets.
compare <- function(results, metric) {
  wide <- dcast(
    results,
    id + model + split + n ~ calibrator,
    value.var = metric
  )
  wide[, difference := LogisticCalibration - Isotonic]
  by_model <- wide[, .(difference = mean(difference)), by = .(id, model, n)]
  by_set <- by_model[, .(difference = mean(difference)), by = .(id, n)]
  by_set[,
    {
      draws <- matrix(sample(difference, .N * 1e5L, replace = TRUE), nrow = .N)
      interval <- quantile(colMeans(draws), c(0.025, 0.975), names = FALSE)
      .(
        data_sets = .N,
        logistic_better = sum(difference < 0),
        difference = round(mean(difference), 5L),
        lower = round(interval[[1L]], 5L),
        upper = round(interval[[2L]], 5L)
      )
    },
    keyby = n
  ]
}

set.seed(2026)
available <- Filter(file.exists, result_file(ids))
results <- rbindlist(lapply(available, fread))
for (metric in c("brier", "log_loss")) {
  cat("\nLogistic calibration - isotonic regression,", metric, "\n")
  print(compare(results, metric), row.names = FALSE)
}

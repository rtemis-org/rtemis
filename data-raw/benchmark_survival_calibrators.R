# benchmark_survival_calibrators.R
# ::rtemis::
# 2026- EDG rtemis.org

# Compares calibrators of survival models on public data sets, by the number of
# calibration cases. `calibrate()` uses `setup_AFT()`, whose distribution is
# "weibull", for a survival model by default; this comparison supports it.
#
# Each split of a data set gives up to 1,000 training cases, nested calibration
# sets of 100 to 1,000 cases, and up to 10,000 evaluation cases, with no case in
# two of them. The base models are calibrated on their risk scores of the
# calibration cases and assessed on the evaluation cases by the integrated Brier
# score. Two references stand beside the accelerated failure time models: the
# uncalibrated model ("None"), and a Cox model of the risk score ("Cox").
#
# Run with:
#   Rscript data-raw/benchmark_survival_calibrators.R <data> <results> [splits] [ids]
#   data     Directory with the output of survset_to_csv.py.
#   results  Directory that keeps one table for each split of a data set. A split
#            with a table is not run again.
#   splits   Number of splits of each data set, 10 by default.
#   ids      Names of data sets separated by commas, all by default.
# The full run takes about ten minutes in one process. Processes with different
# `ids` and one directory share the work; a last call without `ids` prints the
# comparison of all tables.

suppressMessages(devtools::load_all(quiet = TRUE))
suppressMessages(library(data.table))
setDTthreads(1L)

MAX_TRAINING <- 1000L
CALIBRATION_SIZES <- c(100L, 200L, 500L, 1000L)
MAX_EVALUATION <- 10000L
MAX_LEVELS <- 30L
# Columns that state the outcome: the cause of death, and the state of the
# patient two months later.
OUTCOME_COLUMNS <- c("fac_chapter", "fac_sfdm2")
MODELS <- list(
  GLMNET = function() setup_GLMNET(lambda = 0.001),
  AFT = function() setup_AFT(),
  CART = function() setup_CART(),
  Ranger = function() setup_Ranger(num_trees = 100L),
  XGBoost = function() setup_XGBoost(force_nrounds = 100L)
)
DISTRIBUTIONS <- c("weibull", "lognormal", "loglogistic")

arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) < 2L) {
  stop("The first two arguments must be the directories of data and results.")
}
data_directory <- arguments[[1L]]
results_directory <- arguments[[2L]]
n_splits <- if (length(arguments) > 2L) as.integer(arguments[[3L]]) else 10L
ids <- if (length(arguments) > 3L) {
  strsplit(arguments[[4L]], ",", fixed = TRUE)[[1L]]
} else {
  sub("\\.csv$", "", list.files(data_directory, pattern = "\\.csv$"))
}
dir.create(results_directory, showWarnings = FALSE, recursive = TRUE)


# %% Data ----

# Predictors `x1_`, `x2_`, ... and the outcome. Cases without follow-up are
# dropped, and predictors with missing values, one value, or more than
# `MAX_LEVELS` levels.
read_data_set <- function(id) {
  dat <- as.data.frame(fread(
    file.path(data_directory, paste0(id, ".csv")),
    na.strings = ""
  ))
  dat <- dat[dat[["time"]] > 0, ]
  predictors <- setdiff(names(dat), c("pid", "event", "time", OUTCOME_COLUMNS))
  x <- lapply(stats::setNames(nm = predictors), function(name) {
    if (startsWith(name, "fac_")) {
      factor(as.character(dat[[name]]))
    } else {
      as.numeric(dat[[name]])
    }
  })
  usable <- vapply(x, FUN.VALUE = logical(1L), function(v) {
    n_values <- length(unique(v))
    !anyNA(v) && n_values > 1L && (is.numeric(v) || n_values <= MAX_LEVELS)
  })
  x <- as.data.frame(x[usable])
  names(x) <- paste0("x", seq_along(x), "_")
  set_survival_outcome(
    data.frame(
      x,
      time = as.numeric(dat[["time"]]),
      event = as.integer(dat[["event"]])
    ),
    time = "time",
    event = "event"
  )
}


# Factors keep the levels of the training cases, and a case with another level
# takes the first of them. Predictors constant in the training cases are dropped.
fit_levels <- function(dat, training) {
  outcome_column <- ncol(dat)
  for (v in names(which(vapply(dat[-outcome_column], is.factor, TRUE)))) {
    present <- levels(droplevels(dat[[v]][training]))
    values <- as.character(dat[[v]])
    values[!values %in% present] <- present[[1L]]
    dat[[v]] <- factor(values, levels = present)
  }
  varies <- vapply(
    dat[training, -outcome_column, drop = FALSE],
    function(v) length(unique(v)) > 1L,
    TRUE
  )
  dat[c(which(varies), outcome_column)]
}


# %% Reference calibrator ----

# Survival curves of a Cox model of the risk score, whose baseline hazard is the
# estimate `survfit()` gives.
cox_curves <- function(risk, y, new_risk, times) {
  dat <- data.frame(risk = risk)
  dat[["y"]] <- as_Surv(y)
  model <- survival::coxph(y ~ risk, data = dat)
  slope <- stats::coef(model)
  slope[is.na(slope)] <- 0
  center <- mean(risk)
  baseline <- survival::survfit(model, newdata = data.frame(risk = center))
  hazard <- stats::stepfun(
    baseline[["time"]],
    c(0, baseline[["cumhaz"]])
  )(times)
  exp(-outer(exp(slope * (new_risk - center)), hazard))
}


# %% Run ----

run_split <- function(dat, seed) {
  set.seed(seed)
  n <- nrow(dat)
  cases <- sample(n)
  n_training <- min(MAX_TRAINING, floor(0.4 * n))
  n_calibration <- min(max(CALIBRATION_SIZES), floor(0.3 * n))
  training <- cases[seq_len(n_training)]
  calibration <- cases[n_training + seq_len(n_calibration)]
  evaluation <- cases[-seq_len(n_training + n_calibration)]
  evaluation <- evaluation[seq_len(min(length(evaluation), MAX_EVALUATION))]
  dat <- fit_levels(dat, training)
  uncensored <- censoring_survival(outcome(dat[training, ]))
  observed <- outcome(dat[evaluation, ])
  score <- function(survival, times) {
    defined <- uncensored(times) > 0
    integrated_brier_score(
      survival_time(observed),
      survival_event(observed),
      survival[, defined, drop = FALSE],
      times[defined],
      uncensored
    )
  }

  rbindlist(lapply(names(MODELS), function(model_name) {
    row <- function(n, calibrator, value, error = NA_character_) {
      data.table(
        model = model_name,
        n = n,
        calibrator = calibrator,
        ibs = value,
        error = error
      )
    }
    # A fit that fails is a row with its message.
    attempt <- function(n, calibrator, expr) {
      tryCatch(expr, error = function(e) {
        row(n, calibrator, NA_real_, conditionMessage(e))
      })
    }
    fit <- function(dat, hyperparameters) {
      train(
        dat,
        hyperparameters = hyperparameters,
        execution_config = setup_SerialExecution(),
        verbosity = 0L
      )
    }
    attempt(NA_integer_, "model", {
      model <- fit(dat[training, ], MODELS[[model_name]]())
      predicted <- predict(model, features(dat[evaluation, ]), verbosity = 0L)
      new_risk <- calibration_risk(predicted)
      risk <- calibration_risk(
        predict(model, features(dat[calibration, ]), verbosity = 0L)
      )
      times <- model@predicted_training@times
      if (length(unique(new_risk)) == 1L) {
        # One prediction for every case holds no information on calibrators.
        row(NA_integer_, "constant", NA_real_)
      } else {
        sizes <- CALIBRATION_SIZES[CALIBRATION_SIZES <= n_calibration]
        rbind(
          row(0L, "None", score(predicted@survival, predicted@times)),
          rbindlist(lapply(sizes, function(k) {
            first <- seq_len(k)
            y <- outcome(dat[calibration[first], ])
            rbind(
              rbindlist(lapply(DISTRIBUTIONS, function(distribution) {
                attempt(k, distribution, {
                  calibrated <- predict(
                    fit(
                      calibration_frame(model, risk[first], y),
                      setup_AFT(distribution)
                    ),
                    data.table(risk_score = new_risk),
                    verbosity = 0L
                  )
                  row(
                    k,
                    distribution,
                    score(calibrated@survival, calibrated@times)
                  )
                })
              })),
              attempt(k, "Cox", {
                curves <- cox_curves(risk[first], y, new_risk, times)
                row(k, "Cox", score(curves, times))
              })
            )
          }))
        )
      }
    })
  }))
}


result_file <- function(id, split) {
  file.path(results_directory, paste0(id, "_", split, ".csv"))
}

for (id in ids) {
  splits <- Filter(
    function(split) !file.exists(result_file(id, split)),
    seq_len(n_splits)
  )
  if (length(splits) > 0L) {
    dat <- read_data_set(id)
    for (split in splits) {
      results <- run_split(dat, seed = 1000L * split)
      set(results, j = "id", value = id)
      set(results, j = "split", value = split)
      fwrite(results, result_file(id, split))
    }
    cat("Data set", id, "done\n")
  }
}


# %% Comparison ----

# Mean over the data sets of the difference `first` - `second`, which is averaged
# over splits and then over models within each data set. Negative values favor
# `first`. The interval is a 95% bootstrap interval over data sets.
compare <- function(results, first, second) {
  difference <- results[[first]] - results[[second]]
  by_model <- results[,
    .(difference = mean(difference[.I], na.rm = TRUE)),
    by = .(id, model, n)
  ]
  by_set <- by_model[,
    .(difference = mean(difference, na.rm = TRUE)),
    by = .(id, n)
  ]
  by_set[,
    {
      draws <- matrix(sample(difference, .N * 1e5L, replace = TRUE), nrow = .N)
      interval <- quantile(colMeans(draws), c(0.025, 0.975), names = FALSE)
      .(
        data_sets = .N,
        first_better = sum(difference < 0),
        difference = round(mean(difference), 5L),
        lower = round(interval[[1L]], 5L),
        upper = round(interval[[2L]], 5L)
      )
    },
    keyby = n
  ]
}

set.seed(2026)
available <- Filter(
  file.exists,
  unlist(lapply(ids, result_file, split = seq_len(n_splits)))
)
results <- rbindlist(lapply(available, fread), fill = TRUE)
failed <- results[!is.na(error) & nzchar(error)]
cat("\nFits that failed:", nrow(failed), "\n")
if (nrow(failed) > 0L) {
  print(failed[, .N, by = .(id, model, n, calibrator, error)])
}
uncalibrated <- results[
  calibrator == "None",
  .(id, model, split, None = ibs)
]
wide <- dcast(
  results[n > 0L],
  id + model + split + n ~ calibrator,
  value.var = "ibs"
)
wide <- merge(wide, uncalibrated, by = c("id", "model", "split"))
for (pair in list(
  c("lognormal", "weibull"),
  c("loglogistic", "weibull"),
  c("Cox", "weibull"),
  c("weibull", "None")
)) {
  cat("\n", pair[[1L]], " - ", pair[[2L]], "\n", sep = "")
  print(compare(wide, pair[[1L]], pair[[2L]]), row.names = FALSE)
}

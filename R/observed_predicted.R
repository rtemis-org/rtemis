# observed_predicted.R
# ::rtemis::
# 2026- EDG rtemis.org

# %% observed_predicted_table ----
#' Observed and Predicted Values of a Regression Model
#'
#' The observed and predicted values of a fitted regression model for each
#' sample it stores, with the least-squares line of predicted on observed
#' values: the data of an observed-versus-predicted plot, with a bounded number
#' of points.
#'
#' @details
#' `fits` and `summary` are computed from every complete pair of a sample,
#' whatever `max_points`. `max_points` bounds `points` alone: a sample with more
#' complete pairs contributes a random sample of `max_points` pairs,
#' drawn without replacement, and the pairs with the smallest and the largest
#' observed and predicted values, so that the points span the range of the
#' sample. A sample with fewer pairs contributes every pair.
#'
#' The outer resamples of a resampled model are pooled within each sample, as
#' [plot_true_pred()] pools them, so a case appears once for each resample whose
#' sample holds it. Pairs with a missing or non-finite value are left out and
#' counted. Case weights are not used.
#'
#' `rsq` is the R-squared of the least-squares line of predicted on observed
#' values, the one [plot_true_pred()] shows. It differs from the R-squared of
#' [get_metrics()], which compares the predictions with the observed values
#' themselves.
#'
#' A sample with fewer than three complete pairs, or with one distinct observed
#' value, has no line: its `intercept`, `slope`, `sigma`, and `rsq` are NA, and
#' it has no rows in `fits`.
#'
#' @param x `Regression` or `RegressionRes` object.
#' @param sample Optional Character \{"training", "validation", "test"\}: The
#'   sample whose values to return. `NULL` returns every stored sample.
#' @param max_points Optional Integer \[2, Inf): Number of complete pairs above
#'   which the points of a sample are sampled. `NULL` returns every pair.
#' @param seed Optional Integer: Seed of the random sample. `NULL` draws from
#'   the session's random number generator.
#'
#' @return Named list of three data.tables:
#'
#' - `points`: `sample`, `observed`, and `predicted`, one row per returned pair.
#' - `summary`: one row per sample, with `sample`; `n`, the number of complete
#'   pairs; `n_missing`, the number of pairs left out; `n_points`, the number of
#'   returned pairs; `intercept`, `slope`, `sigma` (residual standard error), and
#'   `rsq` of the line; and `min_observed`, `max_observed`, `min_predicted`, and
#'   `max_predicted`.
#' - `fits`: the line of each sample at 200 points over the range of its observed
#'   values, with `sample`, `observed`, `fitted`, and `lower` and `upper`, the
#'   bounds 1.96 standard errors of the fitted mean from the line.
#'
#' @author EDG
#' @export
#' @examples
#' mod <- train(
#'   mtcars[, c("wt", "hp", "mpg")],
#'   hyperparameters = setup_GLM(),
#'   verbosity = 0L
#' )
#' values <- observed_predicted_table(mod, max_points = 10L, seed = 1L)
#' values[["summary"]]
#' head(values[["points"]])
observed_predicted_table <- function(
  x,
  sample = NULL,
  max_points = NULL,
  seed = NULL
) {
  if (!S7_inherits(x, Regression) && !S7_inherits(x, RegressionRes)) {
    abort(
      "`x` must be a Regression or RegressionRes model.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  max_points <- check_max_points(max_points)
  if (!is.null(seed)) {
    seed <- clean_int(seed)
    if (length(seed) != 1L || is.na(seed)) {
      abort(
        "`seed` must be a single integer.",
        class = c("rtemis_value_error", "rtemis_input_error")
      )
    }
  }
  predictions <- get_predictions(x, sample = sample)
  samples <- unique(predictions[["sample"]])
  pieces <- with_seed(
    seed,
    lapply(samples, function(s) {
      rows <- predictions[["sample"]] == s
      observed_predicted_sample(
        s,
        as.numeric(predictions[["true"]][rows]),
        as.numeric(predictions[["predicted"]][rows]),
        max_points
      )
    })
  )
  bind <- function(part) data.table::rbindlist(lapply(pieces, `[[`, part))
  list(
    points = bind("points"),
    summary = bind("summary"),
    fits = bind("fits")
  )
} # /rtemis::observed_predicted_table


# %% check_max_points ----
#' Check a cap on the number of points
#'
#' @param max_points Optional Integer \[2, Inf): Cap.
#'
#' @return Integer scalar, or NULL.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_max_points <- function(max_points) {
  if (is.null(max_points)) {
    return(NULL)
  }
  max_points <- clean_posint(max_points)
  if (length(max_points) != 1L || max_points < 2L) {
    abort(
      "`max_points` must be at least 2.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  max_points
} # /rtemis::check_max_points


# %% observed_predicted_sample ----
#' Points, summary, and line of one sample
#'
#' @param name Character: Sample name.
#' @param observed Numeric: Observed values.
#' @param predicted Numeric: Predicted values.
#' @param max_points Optional Integer: Cap on the sampled points.
#' @param n_fit Integer: Points at which the line is evaluated.
#' @param se_times Numeric: Standard errors each side of the line.
#'
#' @return Named list of data.tables, as `observed_predicted_table()`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
observed_predicted_sample <- function(
  name,
  observed,
  predicted,
  max_points,
  n_fit = 200L,
  se_times = 1.96
) {
  complete <- is.finite(observed) & is.finite(predicted)
  n_missing <- sum(!complete)
  if (n_missing > 0L) {
    observed <- observed[complete]
    predicted <- predicted[complete]
  }
  n <- length(observed)
  selected <- if (is.null(max_points) || n <= max_points) {
    seq_len(n)
  } else {
    sort(unique(c(
      base::sample.int(n, max_points),
      which.min(observed),
      which.max(observed),
      which.min(predicted),
      which.max(predicted)
    )))
  }
  line <- least_squares_line(observed, predicted)
  bounds <- if (n > 0L) {
    c(range(observed), range(predicted))
  } else {
    rep(NA_real_, 4L)
  }
  fits <- if (is.null(line)) {
    data.table::data.table(
      sample = character(),
      observed = numeric(),
      fitted = numeric(),
      lower = numeric(),
      upper = numeric()
    )
  } else {
    grid <- seq(bounds[[1L]], bounds[[2L]], length.out = n_fit)
    fitted <- line[["intercept"]] + line[["slope"]] * grid
    se <- line[["sigma"]] *
      sqrt(1 / n + (grid - line[["mean"]])^2 / line[["ss"]])
    data.table::data.table(
      sample = name,
      observed = grid,
      fitted = fitted,
      lower = fitted - se_times * se,
      upper = fitted + se_times * se
    )
  }
  list(
    points = data.table::data.table(
      sample = rep(name, length(selected)),
      observed = observed[selected],
      predicted = predicted[selected]
    ),
    summary = data.table::data.table(
      sample = name,
      n = n,
      n_missing = n_missing,
      n_points = length(selected),
      intercept = line[["intercept"]] %||% NA_real_,
      slope = line[["slope"]] %||% NA_real_,
      sigma = line[["sigma"]] %||% NA_real_,
      rsq = line[["rsq"]] %||% NA_real_,
      min_observed = bounds[[1L]],
      max_observed = bounds[[2L]],
      min_predicted = bounds[[3L]],
      max_predicted = bounds[[4L]]
    ),
    fits = fits
  )
} # /rtemis::observed_predicted_sample


# %% least_squares_line ----
#' Least-squares line from sums over the data
#'
#' The coefficients, residual standard error, and R-squared of `lm(y ~ x)`,
#' without a model matrix or a QR decomposition, whose size grows with the
#' number of cases.
#'
#' @param x Numeric: Finite values.
#' @param y Numeric: Finite values.
#'
#' @return Named list with `intercept`, `slope`, `sigma`, `rsq`, the `mean` of
#'   `x`, and `ss`, the sum of squares of `x` about its mean; NULL with fewer
#'   than three pairs or one distinct `x`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
least_squares_line <- function(x, y) {
  n <- length(x)
  if (n < 3L) {
    return(NULL)
  }
  x_mean <- mean(x)
  y_mean <- mean(y)
  ss <- sum((x - x_mean)^2)
  if (!(ss > 0)) {
    return(NULL)
  }
  slope <- sum((x - x_mean) * (y - y_mean)) / ss
  intercept <- y_mean - slope * x_mean
  rss <- sum((y - intercept - slope * x)^2)
  tss <- sum((y - y_mean)^2)
  list(
    intercept = intercept,
    slope = slope,
    sigma = sqrt(rss / (n - 2)),
    rsq = if (tss > 0) 1 - rss / tss else NA_real_,
    mean = x_mean,
    ss = ss
  )
} # /rtemis::least_squares_line

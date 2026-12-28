# 079_SurvivalPrediction.R
# ::rtemis::
# 2026- EDG rtemis.org

# %% SURVIVAL_PARTS ----
# How each algorithm obtains the three parts of a survival prediction. `native`
# names the parts the fitted model predicts itself; rtemis derives the others
# from them. `extrapolates` is TRUE where the curve is a formula in time, which
# holds beyond the training follow-up; a step function ends there.
# `rate_scale` is TRUE where the risk score is a rate, which acts on time as a
# factor; the other scores act on its logarithm as a sum.
SURVIVAL_PARTS <- list(
  GLMNET = list(
    native = "risk_score",
    extrapolates = FALSE,
    risk_score = "log hazard ratio",
    survival = "Efron estimate of the baseline hazard, scaled by the hazard ratio"
  ),
  CART = list(
    native = "risk_score",
    extrapolates = FALSE,
    rate_scale = TRUE,
    risk_score = "event rate of the leaf relative to the whole sample",
    survival = "Efron estimate of the baseline hazard, scaled by the relative event rate"
  ),
  Ranger = list(
    native = "survival",
    extrapolates = FALSE,
    risk_score = "cumulative hazard summed over the training event times",
    survival = "cumulative hazard averaged over trees"
  ),
  AFT = list(
    native = c("median_time", "survival"),
    extrapolates = TRUE,
    risk_score = "negative linear predictor of log time",
    median_time = "quantile of the fitted time distribution",
    survival = "fitted time distribution"
  ),
  XGBoost = list(
    native = c("median_time", "survival"),
    extrapolates = TRUE,
    risk_score = "negative predicted location of log time",
    median_time = "quantile of the time distribution set by the hyperparameters",
    survival = "time distribution set by the hyperparameters"
  )
)


# %% SurvivalPrediction ----
#' SurvivalPrediction
#'
#' @description
#' Prediction of a survival model for one set of cases.
#'
#' @field algorithm Character: Algorithm that made the prediction.
#' @field n_models Integer [1, Inf): Number of models the prediction averages.
#' @field risk_score Numeric: Relative risk per case; higher means an earlier
#'   expected event.
#' @field median_time Numeric: Predicted median time to event per case, `NA`
#'   where the curve does not fall to 0.5.
#' @field survival Numeric matrix: Probability of being free of the event, one
#'   row per case and one column per element of `times`.
#' @field times Numeric: Times of the columns of `survival`.
#' @field time_unit Optional Character: Unit of `median_time` and `times`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
SurvivalPrediction <- schema_class(
  name = "SurvivalPrediction",
  package = "rtemis",
  properties = list(
    algorithm = prop_string(
      "",
      description = "Algorithm that made the prediction."
    ),
    n_models = prop_integer(
      1L,
      min = 1L,
      description = "Number of fitted models whose survival curves the prediction averages."
    ),
    risk_score = prop_external(prop_array(
      prop_float(0),
      description = "Relative risk, one value per case; a higher value means an earlier expected event. Its scale depends on the algorithm."
    )),
    median_time = prop_external(prop_array(
      prop_float(NULL, min = 0, nullable = TRUE),
      description = "Predicted median time to event, one value per case; null where the survival curve does not fall to 0.5."
    )),
    survival = prop_external(prop_matrix(
      items = prop_float(1, min = 0, max = 1),
      description = "Probability of being free of the event, one row per case and one column per element of times."
    )),
    times = prop_external(prop_array(
      prop_float(1, exclusive_min = 0),
      description = "Times of the survival columns, in increasing order."
    )),
    time_unit = prop_string(
      NULL,
      enum = SURVIVAL_TIME_UNITS,
      nullable = TRUE,
      description = "Unit of the median times and the times. Unset when not stated."
    )
  ),
  rules = list(
    RowCountMatches(
      id = "survivalprediction.rows.risk_score.median_time",
      left = "risk_score",
      right = "median_time",
      message = "risk_score and median_time must have one value per case."
    ),
    RowCountMatches(
      id = "survivalprediction.rows.risk_score.survival",
      left = "risk_score",
      right = "survival",
      message = "survival must have one row per case."
    ),
    ColumnCountMatches(
      id = "survivalprediction.columns.survival.times",
      matrix = "survival",
      values = "times",
      message = "survival must have one column per element of times."
    )
  ),
  publication = SchemaPublication(
    kind = "report",
    scope = "shared",
    description = "Survival prediction for one sample: a relative risk, a median time to event, and a survival curve per case."
  )
) # /rtemis::SurvivalPrediction


# %% accessors.SurvivalPrediction ----
method(`$`, SurvivalPrediction) <- function(x, name) {
  prop_by_name(x, name)
}

method(`.DollarNames`, SurvivalPrediction) <- function(x, pattern = "") {
  prop_names_matching(x, pattern)
}

method(`[[`, SurvivalPrediction) <- function(x, name) {
  prop_by_name(x, name)
}

method(length, SurvivalPrediction) <- function(x) {
  length(x@risk_score)
}


# %% repr.SurvivalPrediction ----
#' repr `SurvivalPrediction`
#'
#' States for each part whether the model predicts it or it is derived.
#'
#' @param x `SurvivalPrediction` object.
#' @param pad Integer: Left side padding.
#' @param output_type Character \{"ansi", "html", "plain"\}: Output type.
#'
#' @return Character.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(repr, SurvivalPrediction) <- function(
  x,
  pad = 0L,
  output_type = NULL
) {
  n <- length(x@risk_score)
  unreached <- sum(is.na(x@median_time))
  parts <- SURVIVAL_PARTS[[x@algorithm]]
  described <- if (x@n_models > 1L) {
    list(
      risk_score = "derived, negative mean event-free time over the times of the run",
      survival = paste0("mean of the curves of ", x@n_models, " models"),
      median_time = "derived, first time the mean survival is at most 0.5"
    )
  } else if (!is.null(parts)) {
    origin <- function(part) {
      if (part %in% parts[["native"]]) "predicted" else "derived"
    }
    list(
      risk_score = paste0(origin("risk_score"), ", ", parts[["risk_score"]]),
      survival = paste0(origin("survival"), ", ", parts[["survival"]]),
      median_time = paste0(
        origin("median_time"),
        ", ",
        parts[["median_time"]] %||% "first time the survival is at most 0.5"
      )
    )
  } else {
    list(risk_score = "", survival = "", median_time = "")
  }
  paste0(
    repr_S7name("SurvivalPrediction", pad = pad, output_type = output_type),
    strrep(" ", pad),
    format(n, big.mark = ","),
    ngettext(n, " case at ", " cases at "),
    length(x@times),
    ngettext(length(x@times), " time, ", " times, "),
    format_time(min(x@times)),
    " to ",
    format_time(max(x@times), x@time_unit),
    ".\n",
    repr_ls(
      list(
        risk_score = paste0(described[["risk_score"]], "; higher is earlier"),
        median_time = paste0(
          described[["median_time"]],
          if (unreached > 0L) {
            paste0("; not reached for ", unreached, " of ", n)
          }
        ),
        survival = described[["survival"]]
      ),
      print_class = FALSE,
      pad = pad,
      output_type = output_type
    )
  )
} # /rtemis::repr.SurvivalPrediction


# %% print.SurvivalPrediction ----
method(print, SurvivalPrediction) <- function(
  x,
  pad = 0L,
  output_type = NULL,
  ...
) {
  cat(repr(x, pad = pad, output_type = output_type))
  invisible(x)
} # /rtemis::print.SurvivalPrediction

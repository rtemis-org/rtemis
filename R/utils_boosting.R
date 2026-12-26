# utils_boosting.R
# ::rtemis::
# 2026- EDG rtemis.org

# Shared by the LightGBM and XGBoost backends.

# %% factors_to_codes ----
#' Convert the factors of a data set to 0-based integers
#'
#' @param x tabular data: Training set.
#' @param dat_validation Optional tabular data: Validation set.
#' @param verbosity Integer: Verbosity level.
#'
#' @return Named list with elements:
#' - `training`, `validation`: The two sets, converted; `validation` is NULL
#'   without `dat_validation`.
#' - `factors`: Character vector, names of the converted columns.
#' - `preprocessor`: `Preprocessor` object that converts new data; NULL where
#'   `x` has no factor.
#'
#' @author EDG
#' @keywords internal
#' @noRd
factors_to_codes <- function(x, dat_validation = NULL, verbosity = 1L) {
  factors <- names(x)[vapply(x, is.factor, logical(1L))]
  if (length(factors) == 0L) {
    return(list(
      training = x,
      validation = dat_validation,
      factors = factors,
      preprocessor = NULL
    ))
  }
  prp <- preprocess(
    x,
    config = setup_Preprocessor(
      factor2integer = TRUE,
      factor2integer_startat0 = TRUE
    ),
    dat_validation = dat_validation,
    verbosity = verbosity
  )
  converted <- prp@preprocessed
  list(
    training = if (is.null(dat_validation)) {
      converted
    } else {
      converted[["training"]]
    },
    validation = if (!is.null(dat_validation)) converted[["validation"]],
    factors = factors,
    preprocessor = prp
  )
} # /rtemis::factors_to_codes


# %% boosting_importance ----
#' Variable importance of a boosted model
#'
#' The importance table of a backend lists only the predictors in a split; every
#' other predictor has importance zero.
#'
#' @param features Character: Names of all predictors.
#' @param importance Optional data.frame: Importance table of the backend, with
#' columns `Feature`, `Gain`, `Cover`, and `Frequency`; NULL for a model
#' without a split.
#' @param backend Character: Name of the backend package.
#' @param cover Character: Description of the backend's `Cover`, without a
#' final period.
#'
#' @return `VariableImportance` object.
#'
#' @author EDG
#' @keywords internal
#' @noRd
boosting_importance <- function(features, importance, backend, cover) {
  measure <- function(column, kind, ...) {
    values <- numeric(length(features))
    if (NROW(importance) > 0L) {
      at <- match(importance[["Feature"]], features)
      values[at] <- importance[[column]]
    }
    importance_measure(
      features,
      values,
      kind = kind,
      description = paste0(
        ...,
        " (",
        backend,
        "). Predictors in no split have importance zero."
      )
    )
  }
  VariableImportance(
    measures = list(
      Gain = measure(
        "Gain",
        "split_gain",
        "Share of the total gain of all splits, over all trees, that comes ",
        "from splits on the predictor, on the training cases"
      ),
      Cover = measure(
        "Cover",
        "split_cover",
        cover
      ),
      Frequency = measure(
        "Frequency",
        "split_frequency",
        "Share of all splits, over all trees, that use the predictor"
      )
    )
  )
} # /rtemis::boosting_importance

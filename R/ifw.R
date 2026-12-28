# ifw.R
# ::rtemis::
# 2025- EDG rtemis.org

#' Inverse Frequency Weighting
#'
#' @param y Vector: Outcome
#' @param type Character: "case_weights" or "class_weights". What to return.
#' @param verbosity Integer: Verbosity level.
#'
#' @return Numeric vector of weights.
#'
#' @keywords internal
#' @noRd
#' @author EDG
#'
#' @examples
#' y <- factor(sample(c("A", "B"), size = 100, replace = TRUE, prob = c(.1, .9)))
#' ifw(y)
#' ifw(y, type = "class_weights")
ifw <- function(y, type = c("case_weights", "class_weights"), verbosity = 1L) {
  stopifnot(is.factor(y))
  type <- match.arg(type)
  if (verbosity > 0L) {
    msg(
      "Calculating",
      sub("_", " ", type),
      "using Inverse Frequency Weighting."
    )
  }

  # Class weights ----
  inverse_proportions <- 1 / (table(y) / NROW(y))
  class_weights <- structure(
    as.numeric(inverse_proportions / min(inverse_proportions)),
    names = names(inverse_proportions)
  )

  if (type == "class_weights") {
    out <- class_weights
    stopifnot(length(out) == nlevels(y))
  } else {
    out <- class_weights[as.integer(y)]
    stopifnot(length(out) == length(y))
  }
  out
} # /rtemis::ifw


# %% ifw_case_weights ----
#' Inverse frequency case weights of the training and the validation cases
#'
#' The class weights come from the training outcome alone, so that a validation
#' loss weights the classes as the objective of the fit does.
#'
#' @param y Factor: Training outcome.
#' @param y_validation Optional Factor: Validation outcome, with the levels of
#'   `y`.
#' @param verbosity Integer: Verbosity level.
#'
#' @return Named list of Numeric: `weights`, and `weights_validation`, NULL
#'   without a validation outcome.
#'
#' @keywords internal
#' @noRd
#' @author EDG
ifw_case_weights <- function(y, y_validation = NULL, verbosity = 1L) {
  absent <- setdiff(levels(y), as.character(unique(y)))
  if (length(absent) > 0L) {
    rtemis.core::abort(
      "Inverse frequency weighting must have a training case of every class; ",
      ngettext(length(absent), "class ", "classes "),
      paste0("'", absent, "'", collapse = ", "),
      " had none.\nSet `ifw = FALSE`, stratify the resampling on the outcome, ",
      "or remove the level with `droplevels()` where no case has it.",
      class = c("rtemis_value_error", "rtemis_data_error")
    )
  }
  class_weights <- ifw(y, type = "class_weights", verbosity = verbosity)
  list(
    weights = unname(class_weights[as.character(y)]),
    weights_validation = if (!is.null(y_validation)) {
      unname(class_weights[as.character(y_validation)])
    }
  )
} # /rtemis::ifw_case_weights

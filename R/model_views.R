# model_views.R
# ::rtemis::
# 2026- EDG rtemis.org

# Steps shared by the views of a supervised model's stored predictions:
# `survival_table()` and `calibration_table()`. Both read `stored_samples()`.

# %% check_view_variant ----
#' Check the variant of a view of a supervised model
#'
#' @param x `Supervised` or `SupervisedRes` object.
#' @param variant Character \{"aggregate", "per_resample"\}: Requested variant.
#'
#' @return Character: `variant`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_view_variant <- function(x, variant) {
  variant <- match_arg(variant, c("aggregate", "per_resample"))
  if (variant == "per_resample" && !S7_inherits(x, SupervisedRes)) {
    rtemis.core::abort(
      "`variant = \"per_resample\"` requires a resampled model; received a ",
      S7_class(x)@name,
      " object.\nUse `variant = \"aggregate\"`.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  variant
} # /rtemis::check_view_variant


# %% view_units ----
#' Entries of a model's samples that a view describes together
#'
#' @param entries List: Elements of `stored_samples()`.
#' @param variant Character \{"aggregate", "per_resample"\}: Whether the
#'   resamples of a sample are described together.
#'
#' @return List of lists of entries.
#'
#' @author EDG
#' @keywords internal
#' @noRd
view_units <- function(entries, variant) {
  if (variant == "per_resample") {
    return(lapply(entries, list))
  }
  sample <- vapply(entries, `[[`, character(1L), "sample")
  unname(split(entries, factor(sample, levels = unique(sample))))
} # /rtemis::view_units


# %% has_bounds ----
#' Whether confidence bounds hold for the cases of a unit
#'
#' @param unit List: One element of `view_units()`.
#'
#' @return Logical: TRUE where one fitted model predicted each case once.
#'
#' @author EDG
#' @keywords internal
#' @noRd
has_bounds <- function(unit) {
  length(unit) == 1L && unit[[1L]][["independent"]]
} # /rtemis::has_bounds


# %% label_view_rows ----
#' Name the sample and the resample of the rows of a view
#'
#' @param x data.table: Rows of one unit.
#' @param unit List: One element of `view_units()`.
#' @param variant Character \{"aggregate", "per_resample"\}: Variant.
#'
#' @return data.table: `x` with `sample`, and `resample` for the variant
#'   `"per_resample"`, ahead of its columns.
#'
#' @author EDG
#' @keywords internal
#' @noRd
label_view_rows <- function(x, unit, variant) {
  labels <- data.table::data.table(
    sample = rep(unit[[1L]][["sample"]], NROW(x))
  )
  if (variant == "per_resample") {
    labels[["resample"]] <- unit[[1L]][["resample"]]
  }
  cbind(labels, x)
} # /rtemis::label_view_rows


# %% check_group_count ----
#' Check a requested number of groups
#'
#' @param n Integer: Number of groups.
#' @param arg_name Character: Name of the argument in the message.
#'
#' @return Integer scalar.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_group_count <- function(n, arg_name) {
  n <- clean_posint(n, arg_name = arg_name)
  if (length(n) != 1L) {
    rtemis.core::abort(
      "`",
      arg_name,
      "` must be one positive integer; received ",
      length(n),
      " values.",
      class = c("rtemis_length_error", "rtemis_input_error")
    )
  }
  n
} # /rtemis::check_group_count


# %% quantile_group ----
#' Divide values into groups of about equal size
#'
#' The groups lie between quantiles of `x` (type 7). Equal quantiles are
#' collapsed, so equal values share a group. rtemis.draw's `draw_calibration()`
#' bins probabilities by the same rule.
#'
#' @param x Numeric: Values without NA.
#' @param n Integer: Number of groups requested.
#'
#' @return Integer vector: Group of each value, consecutive from 1 and
#'   increasing with `x`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
quantile_group <- function(x, n) {
  breaks <- unique(stats::quantile(
    x,
    seq(0, 1, length.out = n + 1L),
    names = FALSE
  ))
  if (length(breaks) == 1L) {
    return(rep(1L, length(x)))
  }
  interval <- findInterval(
    x,
    breaks,
    rightmost.closed = TRUE,
    all.inside = TRUE
  )
  match(interval, sort(unique(interval)))
} # /rtemis::quantile_group

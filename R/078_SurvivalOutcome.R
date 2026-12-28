# 078_SurvivalOutcome.R
# ::rtemis::
# 2026- EDG rtemis.org

# A survival outcome has two forms. `survival_outcome` is a column of a data
# set: an S3 vector over R's complex type, one element per case, with the time
# in the real part and the event (1) or censoring (0) in the imaginary part.
# Two doubles per element keep the pair together under every row operation of
# data.frame, data.table, and tibble, none of which accept a `survival::Surv`
# matrix alike. `SurvivalOutcome` is the published form a fitted model stores:
# an S7 object with one array for the times and one for the events.
# Code outside this file reads the parts with `survival_time()` and
# `survival_event()`.

# %% SURVIVAL_TIME_UNITS ----
# Units a survival time can be stated in.
SURVIVAL_TIME_UNITS <- c(
  "seconds",
  "minutes",
  "hours",
  "days",
  "weeks",
  "months",
  "years"
)


# %% survival_outcome ----
#' Survival outcome
#'
#' Combine the time and the event indicator of each case into one vector, which
#' can be a column of a data.frame, data.table, or tibble.
#'
#' @details
#' The outcome is right-censored: a case with an event has its event at `time`,
#' and a case without one is known to be free of the event up to `time`.
#'
#' `event` states which cases had the event as `TRUE` or 1. Any other coding is
#' refused, because which code means the event cannot be read from the data:
#' for a status coded 1 for censored and 2 for dead, use
#' `event = status == 2`.
#'
#' A case with a missing time or a missing event is missing (`NA`).
#'
#' Combine outcomes only in the same unit of time. `c()`, `rbind()` on data
#' frames, and assignment into a data.frame check it. data.table's `rbind()` and
#' `:=` copy the values without a check and keep the first unit.
#'
#' To turn two columns of a data set into its outcome, use
#' [set_survival_outcome], which also removes the two columns from the
#' predictors. [survival_time] and [survival_event] read the two parts of an
#' outcome.
#'
#' @param time Numeric (0, Inf): Time to the event or to censoring.
#' @param event Logical, or numeric \{0, 1\}: Whether the event was observed at
#' `time`.
#' @param time_unit Optional Character \{"seconds", "minutes", "hours", "days",
#' "weeks", "months", "years"\}: Unit of `time`.
#'
#' @return Vector of class `survival_outcome`, one element per case.
#'
#' @author EDG
#' @export
#' @examples
#' survival_outcome(
#'   time = c(5, 8, 12),
#'   event = c(TRUE, FALSE, TRUE),
#'   time_unit = "months"
#' )
survival_outcome <- function(time, event, time_unit = NULL) {
  if (!is.numeric(time)) {
    rtemis.core::abort(
      "`time` must be numeric, not ",
      class(time)[[1L]],
      ".",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  if (!is.numeric(event) && !is.logical(event)) {
    rtemis.core::abort(
      "`event` must be logical or 0 and 1, not ",
      class(event)[[1L]],
      ".\nState which value is the event, for example ",
      '`event = status == "dead"`.',
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  if (length(time) != length(event)) {
    rtemis.core::abort(
      "`time` and `event` must have the same length; received ",
      length(time),
      " times and ",
      length(event),
      " events.",
      class = c("rtemis_length_error", "rtemis_input_error")
    )
  }
  bad_event <- setdiff(unique(as.numeric(event)), c(0, 1, NA))
  if (length(bad_event) > 0L) {
    codes <- sort(unique(as.numeric(event)))
    rtemis.core::abort(
      "`event` must be logical or 0 and 1; received the values ",
      paste(utils::head(codes, 5L), collapse = ", "),
      if (length(codes) > 5L) ", ...",
      ".\nState which value is the event, for example `event = status == ",
      codes[[length(codes)]],
      "`.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  time <- as.numeric(time)
  n_bad <- sum(!is.na(time) & (!is.finite(time) | time <= 0))
  if (n_bad > 0L) {
    rtemis.core::abort(
      "`time` must be finite and greater than 0; ",
      n_bad,
      ngettext(n_bad, " value is not.", " values are not."),
      "\nRemove a case with no follow-up, or state its time in a finer unit.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  if (!is.null(time_unit)) {
    check_character_scalar(time_unit)
    check_enum(time_unit, SURVIVAL_TIME_UNITS)
  }
  new_survival_outcome(time, as.numeric(event), time_unit)
} # /rtemis::survival_outcome


# %% new_survival_outcome ----
#' Build a `survival_outcome` from checked parts
#'
#' @param time Numeric: Times.
#' @param event Numeric \{0, 1\}: Events.
#' @param time_unit Optional Character: Unit of `time`.
#'
#' @return `survival_outcome` vector.
#'
#' @author EDG
#' @keywords internal
#' @noRd
new_survival_outcome <- function(time, event, time_unit = NULL) {
  out <- complex(real = time, imaginary = event)
  out[is.na(time) | is.na(event)] <- NA_complex_
  structure(out, class = "survival_outcome", time_unit = time_unit)
} # /rtemis::new_survival_outcome


# %% is_survival_outcome ----
#' Is the input a survival outcome
#'
#' @param x Any object.
#'
#' @return Logical scalar.
#'
#' @author EDG
#' @keywords internal
#' @noRd
is_survival_outcome <- function(x) {
  inherits(x, "survival_outcome")
} # /rtemis::is_survival_outcome


# %% SurvivalOutcome ----
#' SurvivalOutcome
#'
#' @description
#' The survival outcome of one sample, as a fitted model stores and publishes
#' it.
#'
#' @field time Numeric: Time to the event or to censoring, per case.
#' @field event Integer \{0, 1\}: 1 for a case with the event at `time`.
#' @field time_unit Optional Character: Unit of `time`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
SurvivalOutcome <- schema_class(
  name = "SurvivalOutcome",
  package = "rtemis",
  properties = list(
    time = prop_external(prop_array(
      prop_float(NULL, exclusive_min = 0, nullable = TRUE),
      description = "Time to the event or to censoring, one value per case; null when missing."
    )),
    event = prop_external(prop_array(
      prop_integer(NULL, min = 0L, max = 1L, nullable = TRUE),
      description = "1 for a case with the event at its time, 0 for a case censored at its time; null when missing."
    )),
    time_unit = prop_string(
      NULL,
      enum = SURVIVAL_TIME_UNITS,
      nullable = TRUE,
      description = "Unit of the times. Unset when not stated."
    )
  ),
  rules = list(RowCountMatches(
    id = "survivaloutcome.rows.time.event",
    left = "time",
    right = "event",
    message = "time and event must have one value per case."
  )),
  publication = SchemaPublication(
    kind = "report",
    scope = "shared",
    description = "Right-censored survival outcome of one sample: a time and an event indicator per case."
  )
) # /rtemis::SurvivalOutcome


# %% length.SurvivalOutcome ----
# Number of cases, as for the `survival_outcome` vector.
method(length, SurvivalOutcome) <- function(x) {
  length(x@time)
}


# %% as_SurvivalOutcome ----
#' Convert a survival column to its stored form
#'
#' @param x Optional `survival_outcome` vector.
#'
#' @return `SurvivalOutcome` object, or NULL.
#'
#' @author EDG
#' @keywords internal
#' @noRd
as_SurvivalOutcome <- function(x) {
  if (is.null(x) || S7_inherits(x, SurvivalOutcome)) {
    return(x)
  }
  SurvivalOutcome(
    time = survival_time(x),
    event = as.integer(survival_event(x)),
    time_unit = survival_time_unit(x)
  )
} # /rtemis::as_SurvivalOutcome


# %% check_is_survival_outcome ----
#' Require a survival outcome in either of its forms
#'
#' @param x Any object.
#' @param arg_name Character: Name of the argument in the message.
#'
#' @return NULL, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_is_survival_outcome <- function(x, arg_name = "x") {
  if (!is_survival_outcome(x) && !S7_inherits(x, SurvivalOutcome)) {
    rtemis.core::abort(
      "`",
      arg_name,
      "` must be a survival outcome, not ",
      class(x)[[1L]],
      ".\nBuild one from times and events with `survival_outcome()`; ",
      "the outcome column of a data set is `outcome(dat)`.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  invisible(NULL)
} # /rtemis::check_is_survival_outcome


# %% survival_time ----
#' Read the parts of a survival outcome
#'
#' `survival_time()` returns the time of each case, and `survival_event()`
#' returns whether its event was observed.
#'
#' @details
#' The two vectors have one element per case, in the order of `x`, and both are
#' `NA` for a case whose outcome is missing. The time of a case with an event
#' is the time of the event; the time of a case without one is the time of
#' censoring, up to which the case is known to be free of the event.
#'
#' `survival_outcome(survival_time(x), survival_event(x), time_unit)` gives the
#' outcome again.
#'
#' @param x Survival outcome: The output of [survival_outcome], such as the
#' outcome column of a data set, or the outcome a survival model stores, such
#' as `model@y_training`.
#'
#' @return `survival_time()` returns a numeric vector, in the unit of time of
#' `x`. `survival_event()` returns a numeric vector: 1 for an observed event, 0
#' for a censored case.
#'
#' @seealso [survival_outcome], [set_survival_outcome]
#'
#' @author EDG
#' @export
#' @examples
#' x <- survival_outcome(
#'   time = c(5, 8, 12),
#'   event = c(TRUE, FALSE, TRUE),
#'   time_unit = "months"
#' )
#' survival_time(x)
#' survival_event(x)
#' # Proportion of cases with an observed event
#' mean(survival_event(x))
survival_time <- function(x) {
  check_is_survival_outcome(x)
  if (S7_inherits(x, SurvivalOutcome)) x@time else as.vector(Re(unclass(x)))
} # /rtemis::survival_time


# %% survival_event ----
#' @rdname survival_time
#' @export
survival_event <- function(x) {
  check_is_survival_outcome(x)
  if (S7_inherits(x, SurvivalOutcome)) {
    as.numeric(x@event)
  } else {
    as.vector(Im(unclass(x)))
  }
} # /rtemis::survival_event


# %% survival_time_unit ----
#' Time unit of a survival outcome
#'
#' @param x `survival_outcome` vector or `SurvivalOutcome` object.
#'
#' @return Character, or NULL when not stated.
#'
#' @author EDG
#' @keywords internal
#' @noRd
survival_time_unit <- function(x) {
  if (S7_inherits(x, SurvivalOutcome)) {
    x@time_unit
  } else {
    attr(x, "time_unit", exact = TRUE)
  }
} # /rtemis::survival_time_unit


# %% format_time ----
#' Format a survival time for printing
#'
#' @param x Numeric scalar: Time.
#' @param time_unit Optional Character: Unit of `x`.
#'
#' @return Character.
#'
#' @author EDG
#' @keywords internal
#' @noRd
format_time <- function(x, time_unit = NULL) {
  paste(c(format(x, digits = 4L, big.mark = ","), time_unit), collapse = " ")
} # /rtemis::format_time


# %% as_Surv ----
#' `survival::Surv` form of a survival outcome
#'
#' The survival namespace takes about half a second to load, so it is reached
#' here, at the backend boundary, and nowhere on the path of other outcomes.
#'
#' @param x `survival_outcome` vector or `SurvivalOutcome` object.
#'
#' @return `Surv` object.
#'
#' @author EDG
#' @keywords internal
#' @noRd
as_Surv <- function(x) {
  survival::Surv(survival_time(x), survival_event(x))
} # /rtemis::as_Surv


# %% restore_survival_outcome ----
#' Give rows of a survival outcome the attributes of the outcome
#'
#' Every vector method rebuilds its result here, so that a subset of the rows
#' keeps the time unit and the run's time grid.
#'
#' @param values Complex vector: Times and events.
#' @param x `survival_outcome` vector: Source of the attributes.
#'
#' @return `survival_outcome` vector.
#'
#' @author EDG
#' @keywords internal
#' @noRd
restore_survival_outcome <- function(values, x) {
  structure(
    as.vector(values),
    class = "survival_outcome",
    time_unit = attr(x, "time_unit", exact = TRUE),
    times = attr(x, "times", exact = TRUE)
  )
} # /rtemis::restore_survival_outcome


# %% survival_outcome vector methods ----
#' @export
#' @noRd
`[.survival_outcome` <- function(x, i) {
  restore_survival_outcome(unclass(x)[i], x)
}

#' @export
#' @noRd
`[[.survival_outcome` <- function(x, i) {
  restore_survival_outcome(unclass(x)[[i]], x)
}

#' @export
#' @noRd
`[<-.survival_outcome` <- function(x, i, value) {
  if (!is_survival_outcome(value) && !all(is.na(value))) {
    rtemis.core::abort(
      "A value assigned into a survival outcome must be a survival outcome, not ",
      class(value)[[1L]],
      ".\nBuild it with `survival_outcome(time, event)`.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  if (is_survival_outcome(value)) {
    check_same_time_unit(x, value)
  }
  out <- unclass(x)
  out[i] <- as.complex(unclass(value))
  restore_survival_outcome(out, x)
}

#' @export
#' @noRd
`[[<-.survival_outcome` <- function(x, i, value) {
  if (length(value) != 1L) {
    rtemis.core::abort(
      "The value assigned to one case of a survival outcome must have length 1, not ",
      length(value),
      ".",
      class = c("rtemis_length_error", "rtemis_input_error")
    )
  }
  x[i] <- value
  x
}

#' @export
#' @noRd
`length<-.survival_outcome` <- function(x, value) {
  x[seq_len(value)]
}

#' @export
#' @noRd
c.survival_outcome <- function(...) {
  parts <- list(...)
  first <- parts[[1L]]
  for (part in parts[-1L]) {
    if (!is_survival_outcome(part)) {
      rtemis.core::abort(
        "A survival outcome combines only with survival outcomes, not ",
        class(part)[[1L]],
        ".",
        class = c("rtemis_type_error", "rtemis_input_error")
      )
    }
    check_same_time_unit(first, part)
  }
  restore_survival_outcome(
    unlist(lapply(parts, function(part) as.complex(unclass(part)))),
    first
  )
}

#' @export
#' @noRd
rep.survival_outcome <- function(x, ...) {
  x[rep(seq_along(x), ...)]
}

#' @export
#' @noRd
unique.survival_outcome <- function(x, incomparables = FALSE, ...) {
  x[!duplicated(unclass(x))]
}

#' @export
#' @noRd
format.survival_outcome <- function(x, ...) {
  time <- survival_time(x)
  out <- paste0(format(time, ...), ifelse(survival_event(x) == 0, "+", " "))
  out[is.na(time)] <- "NA"
  out
}

#' @export
#' @noRd
as.character.survival_outcome <- function(x, ...) {
  time <- survival_time(x)
  out <- paste0(as.character(time), ifelse(survival_event(x) == 0, "+", ""))
  out[is.na(time)] <- NA_character_
  out
}

#' @export
#' @noRd
print.survival_outcome <- function(x, ...) {
  unit <- survival_time_unit(x)
  events <- sum(survival_event(x), na.rm = TRUE)
  cat(
    "Survival outcome: ",
    length(x),
    ngettext(length(x), " case, ", " cases, "),
    events,
    ngettext(events, " event", " events"),
    if (!is.null(unit)) paste0(", time in ", unit),
    ". + marks a censored case.\n",
    sep = ""
  )
  print(format(x), quote = FALSE, ...)
  invisible(x)
}

#' @export
#' @noRd
summary.survival_outcome <- function(object, ...) {
  time <- survival_time(object)
  time <- time[!is.na(time)]
  c(
    Cases = length(object),
    Events = sum(survival_event(object), na.rm = TRUE),
    `Min. time` = if (length(time)) min(time) else NA_real_,
    `Median time` = if (length(time)) stats::median(time) else NA_real_,
    `Max. time` = if (length(time)) max(time) else NA_real_
  )
}

#' @export
#' @noRd
as.data.frame.survival_outcome <- function(x, ...) {
  as.data.frame.vector(x, ..., nm = "survival")
}


# %% abort_survival_arithmetic ----
#' Refuse an operation that reads a survival outcome as one number
#'
#' R's complex type supports arithmetic, and `mean(abs(y - p))` on it returns a
#' number that looks like an error measure. Numeric coercion keeps the time and
#' drops the event.
#'
#' @param operation Character: The operation.
#'
#' @return Does not return.
#'
#' @author EDG
#' @keywords internal
#' @noRd
abort_survival_arithmetic <- function(operation) {
  rtemis.core::abort(
    "`",
    operation,
    "` does not apply to a survival outcome, which holds a time and an event ",
    "indicator for each case.",
    class = c("rtemis_unsupported_error", "rtemis_input_error")
  )
} # /rtemis::abort_survival_arithmetic

#' @export
#' @noRd
Ops.survival_outcome <- function(e1, e2) {
  if (!.Generic %in% c("==", "!=") || nargs() == 1L) {
    abort_survival_arithmetic(.Generic)
  }
  if (!is_survival_outcome(e1) || !is_survival_outcome(e2)) {
    abort_survival_arithmetic(.Generic)
  }
  check_same_time_unit(e1, e2)
  e1 <- as.complex(unclass(e1))
  e2 <- as.complex(unclass(e2))
  if (.Generic == "==") e1 == e2 else e1 != e2
}

#' @export
#' @noRd
Math.survival_outcome <- function(x, ...) {
  abort_survival_arithmetic(.Generic)
}

#' @export
#' @noRd
Complex.survival_outcome <- function(z) {
  abort_survival_arithmetic(.Generic)
}

#' @export
#' @noRd
Summary.survival_outcome <- function(..., na.rm = FALSE) {
  abort_survival_arithmetic(.Generic)
}

#' @export
#' @noRd
mean.survival_outcome <- function(x, ...) {
  abort_survival_arithmetic("mean")
}

#' @exportS3Method stats::median
#' @noRd
median.survival_outcome <- function(x, na.rm = FALSE, ...) {
  abort_survival_arithmetic("median")
}

#' @export
#' @noRd
as.double.survival_outcome <- function(x, ...) {
  abort_survival_arithmetic("as.numeric")
}

#' @export
#' @noRd
as.integer.survival_outcome <- function(x, ...) {
  abort_survival_arithmetic("as.integer")
}

#' @export
#' @noRd
xtfrm.survival_outcome <- function(x) {
  abort_survival_arithmetic("sort")
}


# %% check_same_time_unit ----
#' Require two survival outcomes to state the same time unit
#'
#' @param x,y `survival_outcome` vectors.
#' @param x_name,y_name Character: What each is called in the message.
#'
#' @return NULL, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_same_time_unit <- function(
  x,
  y,
  x_name = "the first survival outcome",
  y_name = "the second"
) {
  unit_x <- survival_time_unit(x)
  unit_y <- survival_time_unit(y)
  if (!identical(unit_x, unit_y)) {
    rtemis.core::abort(
      "Survival outcomes must have the same time unit: ",
      x_name,
      " has ",
      unit_x %||% "none",
      ", ",
      y_name,
      " has ",
      unit_y %||% "none",
      ".",
      class = c("rtemis_value_error", "rtemis_data_error")
    )
  }
  invisible(NULL)
} # /rtemis::check_same_time_unit


# %% set_survival_outcome ----
#' Set a survival outcome from two columns
#'
#' Replace the time and event columns of a data set with one survival outcome,
#' placed last, where [train] reads the outcome.
#'
#' @details
#' Both source columns are removed, so neither can be used as a predictor. The
#' outcome column is named `survival`.
#'
#' For an outcome held in one column, use [set_outcome].
#'
#' @param dat tabular dataset.
#' @param time Character: Name of the column with the time to the event or to
#' censoring.
#' @param event Character: Name of the column stating whether the event was
#' observed: logical, or numeric 0 and 1.
#' @param time_unit Optional Character \{"seconds", "minutes", "hours", "days",
#' "weeks", "months", "years"\}: Unit of the time.
#'
#' @return Object of the same class as `dat`, with a [survival_outcome] as its
#' last column.
#'
#' @author EDG
#' @export
#' @examples
#' dat <- data.frame(
#'   age = c(61, 54, 70),
#'   days = c(310, 455, 120),
#'   died = c(TRUE, FALSE, TRUE)
#' )
#' set_survival_outcome(dat, time = "days", event = "died", time_unit = "days")
set_survival_outcome <- function(dat, time, event, time_unit = NULL) {
  check_inherits(dat, "data.frame")
  check_character_scalar(time)
  check_character_scalar(event)
  missing_columns <- setdiff(c(time, event), names(dat))
  if (length(missing_columns) > 0L) {
    rtemis.core::abort(
      ngettext(length(missing_columns), "Column ", "Columns "),
      paste0('"', missing_columns, '"', collapse = " and "),
      " not found in the data.\nThe data has: ",
      paste(names(dat), collapse = ", "),
      ".",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  if (time == event) {
    rtemis.core::abort(
      "`time` and `event` must name two columns; both name \"",
      time,
      "\".",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  kept <- setdiff(names(dat), c(time, event))
  if ("survival" %in% kept) {
    rtemis.core::abort(
      "The data must have no other column named \"survival\", the name of the ",
      "outcome column.\nRename or remove it.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  value <- survival_outcome(dat[[time]], dat[[event]], time_unit = time_unit)
  if (is.data.table(dat)) {
    out <- dat[, kept, with = FALSE]
    set(out, j = "survival", value = value)
    out[]
  } else {
    out <- dat[, kept, drop = FALSE]
    out[["survival"]] <- value
    out
  }
} # /rtemis::set_survival_outcome


# %% SurvivalOutcomeConfig ----
#' SurvivalOutcomeConfig
#'
#' @description
#' The two columns that hold a survival outcome in a data file. A file has no
#' type for the combined column, so a config names its parts.
#'
#' @field time Character: Name of the column of times.
#' @field event Character: Name of the column of event indicators.
#' @field time_unit Optional Character: Unit of the times.
#'
#' @author EDG
#' @keywords internal
#' @noRd
SurvivalOutcomeConfig <- schema_class(
  name = "SurvivalOutcomeConfig",
  package = "rtemis",
  properties = list(
    time = prop_string(
      description = "Name of the column holding each case's time to the event or to censoring, greater than 0."
    ),
    event = prop_string(
      description = "Name of the column holding whether the event was observed: true or 1 for an event, false or 0 for censoring."
    ),
    time_unit = prop_string(
      NULL,
      enum = SURVIVAL_TIME_UNITS,
      nullable = TRUE,
      description = "Unit of the times. Unset leaves the unit unstated."
    )
  ),
  publication = SchemaPublication(
    role = "document",
    title = "rtemis SurvivalOutcomeConfig",
    # `survivaloutcome` is the stored outcome of a sample.
    slug = "survivaloutcomeconfig",
    structural = c("time", "event"),
    description = "Language-independent config naming the two columns that hold a right-censored survival outcome: the time and the event indicator.",
    order = 9L,
    kind = "config"
  ),
  rules = list(DisjointStrings(
    id = "survivaloutcomeconfig.time.event",
    left = "time",
    right = "event",
    message = "time and event must name two different columns."
  ))
) # /rtemis::SurvivalOutcomeConfig

method(repr, SurvivalOutcomeConfig) <- function(
  x,
  pad = 0L,
  output_type = NULL
) {
  paste0(
    repr_S7name(x, pad = pad, output_type = output_type),
    repr_ls(
      props(x),
      pad = pad,
      print_class = FALSE,
      output_type = output_type
    )
  )
} # /rtemis::repr.SurvivalOutcomeConfig

method(print, SurvivalOutcomeConfig) <- function(
  x,
  pad = 0L,
  output_type = NULL,
  ...
) {
  cat(repr(x, pad = pad, output_type = output_type))
  invisible(x)
} # /rtemis::print.SurvivalOutcomeConfig


# %% setup_SurvivalOutcome ----
#' Setup a Survival Outcome
#'
#' Name the two columns that hold a survival outcome, for the `outcome` of
#' [setup_SuperConfig] or [setup_SuperConfigLive].
#'
#' @details
#' [train] combines the two columns into one outcome column with
#' [set_survival_outcome] after reading the data, and excludes both from the
#' predictors. For data already in memory, call [set_survival_outcome] and pass
#' the result to [train].
#'
#' [validate_config] checks from the types and the number of distinct values that
#' the two columns can hold a survival outcome. [train] checks the values: times
#' greater than 0, and events of 0 and 1.
#'
#' @param time Character: Name of the column of times, greater than 0.
#' @param event Character: Name of the column of event indicators: TRUE or 1 for
#' an observed event; FALSE or 0 for a censored case.
#' @param time_unit Optional Character \{"seconds", "minutes", "hours", "days", "weeks", "months", "years"\}: Unit of the times.
#'
#' @return `SurvivalOutcomeConfig` object.
#'
#' @author EDG
#' @export
#' @examples
#' setup_SuperConfig(
#'   outcome = setup_SurvivalOutcome(
#'     time = "days",
#'     event = "died",
#'     time_unit = "days"
#'   ),
#'   hyperparameters = setup_AFT()
#' )
setup_SurvivalOutcome <- function(time, event, time_unit = NULL) {
  check_character_scalar(time)
  check_character_scalar(event)
  apply_setup_defaults(SurvivalOutcomeConfig)
  SurvivalOutcomeConfig(time = time, event = event, time_unit = time_unit)
} # /rtemis::setup_SurvivalOutcome


# %% .list_to_SurvivalOutcomeConfig ----
#' @keywords internal
#' @noRd
.list_to_SurvivalOutcomeConfig <- function(x) {
  if (S7_inherits(x, SurvivalOutcomeConfig)) {
    return(x)
  }
  params <- .drop_meta_keys(x)
  check_wire_keys(
    params,
    names(formals(setup_SurvivalOutcome)),
    "survival outcome"
  )
  absent <- setdiff(c("time", "event"), names(params))
  if (length(absent) > 0L) {
    rtemis.core::abort(
      "A survival outcome must name its `time` and `event` columns; missing: ",
      paste0("`", absent, "`", collapse = ", "),
      ".",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  do.call(setup_SurvivalOutcome, Filter(Negate(is.null), params))
} # /rtemis::.list_to_SurvivalOutcomeConfig


# %% split_survival_columns ----
#' Replace each survival outcome of a data set with its time and event columns
#'
#' The portable form of the data: no file format and no other language has a
#' type for the combined column. The columns take the outcome's place, named
#' `<outcome>.time` and `<outcome>.event`.
#'
#' @param x data.frame, data.table, or tibble.
#'
#' @return `x` where it holds no survival outcome, otherwise a data.frame.
#'
#' @author EDG
#' @keywords internal
#' @noRd
split_survival_columns <- function(x) {
  is_survival <- vapply(x, is_survival_outcome, logical(1L))
  if (!any(is_survival)) {
    return(x)
  }
  columns <- lapply(names(x), function(nm) {
    value <- x[[nm]]
    if (!is_survival_outcome(value)) {
      return(stats::setNames(list(value), nm))
    }
    stats::setNames(
      list(survival_time(value), as.integer(survival_event(value))),
      paste0(nm, c(".time", ".event"))
    )
  })
  as.data.frame(
    unlist(columns, recursive = FALSE),
    check.names = FALSE,
    optional = TRUE
  )
} # /rtemis::split_survival_columns


# %% check_survival_outcome ----
#' Check the survival outcome of the data sets of a run
#'
#' Rows can be assembled by functions that keep the first part's attributes, so
#' the values are checked again here rather than trusted from the constructor.
#'
#' @param x Tabular data: Training set, outcome last.
#' @param dat_validation Optional tabular data: Validation set.
#' @param dat_test Optional tabular data: Test set.
#'
#' @return NULL, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_survival_outcome <- function(x, dat_validation = NULL, dat_test = NULL) {
  sets <- Filter(
    Negate(is.null),
    list(training = x, validation = dat_validation, test = dat_test)
  )
  for (nm in names(sets)) {
    y <- outcome(sets[[nm]])
    if (anyNA(y)) {
      rtemis.core::abort(
        "The ",
        nm,
        " set's survival outcome must have no missing values; ",
        sum(is.na(y)),
        " are missing.",
        class = c("rtemis_missing_data", "rtemis_data_error")
      )
    }
    time <- survival_time(y)
    if (
      any(!is.finite(time) | time <= 0) || !all(survival_event(y) %in% c(0, 1))
    ) {
      rtemis.core::abort(
        "The ",
        nm,
        " set's survival outcome must hold times greater than 0 and events of ",
        "0 or 1.\nBuild it with `set_survival_outcome()`.",
        class = c("rtemis_value_error", "rtemis_data_error")
      )
    }
    if (nm != "training") {
      check_same_time_unit(
        outcome(x),
        y,
        "the training set",
        paste("the", nm, "set")
      )
    }
  }
  y <- outcome(x)
  if (sum(survival_event(y)) == 0) {
    rtemis.core::abort(
      "The training set's survival outcome must include at least one event; ",
      "all ",
      length(y),
      " cases are censored.",
      class = c("rtemis_value_error", "rtemis_data_error")
    )
  }
  # A column equal to the time or the event is the outcome under another name.
  time <- survival_time(y)
  event <- survival_event(y)
  leaks <- vapply(
    features(x),
    function(column) {
      if (is.factor(column)) {
        # Codes 1 and 2 of a two-level factor, in either order of the levels.
        codes <- as.integer(column) - 1L
        return(
          nlevels(column) == 2L &&
            !anyNA(codes) &&
            length(unique(event)) == 2L &&
            (all(codes == event) || all(codes == 1 - event))
        )
      }
      if (!is.numeric(column) || anyNA(column)) {
        return(FALSE)
      }
      all(column == time) ||
        (length(unique(event)) == 2L && all(column == event))
    },
    logical(1L)
  )
  if (any(leaks)) {
    rtemis.core::abort(
      "Predictors must not repeat the survival outcome: ",
      paste0("`", names(leaks)[leaks], "`", collapse = ", "),
      ngettext(sum(leaks), " equals", " equal"),
      " its time or event.\nBuild the outcome with `set_survival_outcome()`, ",
      "which removes both columns.",
      class = c("rtemis_value_error", "rtemis_data_error")
    )
  }
  invisible(NULL)
} # /rtemis::check_survival_outcome


# %% check_task_supported ----
#' Stop when a function does not support a model's task
#'
#' @param type Character: Task, one of `SUPERVISED_TYPES`.
#' @param what Character: Name of the function, without parentheses.
#' @param supported Character: Tasks it supports.
#'
#' @return NULL, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_task_supported <- function(
  type,
  what,
  supported = c("Regression", "Classification")
) {
  if (type %in% supported) {
    return(invisible(NULL))
  }
  rtemis.core::abort(
    "`",
    what,
    "()` supports ",
    paste(tolower(supported), collapse = " and "),
    ", not ",
    tolower(type),
    ".",
    class = c("rtemis_unsupported_error", "rtemis_input_error")
  )
} # /rtemis::check_task_supported

# 070_Hyperparameters.R
# ::rtemis::
# 2025- EDG rtemis.org

# References ----
# S7
# - https://github.com/RConsortium/S7
# - https://rconsortium.github.io/S7/
# LightGBM parameters
# - https://lightgbm.readthedocs.io/en/latest/Parameters.html

# Architecture ----
# Every `*Hyperparameters` class declares its hyperparameters with the
# `prop_*` factories (010_Props.R): one declaration per hyperparameter carries
# the type, default, bounds, enum, tunability, and description, from which S7
# validators, the tunable/fixed name vectors, the `hyperparameters` list, and
# the JSON Schema (S7_to_JSONSchema) are all generated. Parameters whose R
# type cannot be expressed as a JSON type (e.g. character-or-function) are
# declared as plain S7 properties: still stored and validated by class, but
# non-tunable and excluded from schemas via `exclude`.
#
# The abstract `Hyperparameters` superclass provides computed properties:
# - `hyperparameters`: assembles the named list from the subclass's own
#   properties (getter), and routes assignments back to the properties, where
#   they are validated (setter). Changing a constant is an error.
# - `tunable_hyperparameters` / `fixed_hyperparameters`: derived from specs.
# - `tuned`: derived from current values via `get_tuned_status()` unless the
#   Tuner has set a status explicitly (backing store `.tuned`; NA = derive).
# Subclasses use S7's default constructors (defaults come from the specs);
# `setup_*` functions clean user input and construct.

# %% Constants ----
# `tuned` values ----
# -9: Set by Tuner: Actively being tuned (Values fixed by Tuner).
# -2: Not tunable (No tunable_hyperparameters).
# -1: Not tunable (tunable_hyperparameters exist, but none of them have more than one value).
#  0: Untuned but tunable (search values present, or a tune-on-NULL parameter is unset).
#  1: Set by Tuner: Tuned (Started as 0, set to 1 when tuned).
TUNED_STATUS_TUNING <- -9L
TUNED_STATUS_NOT_TUNABLE <- -2L
TUNED_STATUS_NO_SEARCH_VALUES <- -1L
TUNED_STATUS_UNTUNED <- 0L
TUNED_STATUS_TUNED <- 1L

# `resampled` values ----
# 0: Running on single training set.
# 1: Running on resampled training sets.

# %% hp_prop_names ----
#' Names of a Hyperparameters subclass's own (hyperparameter) properties
#'
#' All properties declared by the subclass itself -- factory-built or plain --
#' excluding the properties inherited from `Hyperparameters`.
#'
#' @param x S7 class (a `Hyperparameters` subclass).
#'
#' @return Character vector of property names.
#'
#' @author EDG
#' @keywords internal
#' @noRd
hp_prop_names <- function(x) {
  own_prop_names(x, Hyperparameters)
} # /rtemis::hp_prop_names


# %% hp_prop_values ----
#' Collect hyperparameter property values from an instance
#'
#' Named list of the subclass's own property values. Unset hyperparameters
#' read as NULL.
#'
#' @param self `Hyperparameters` object.
#'
#' @return Named list.
#'
#' @author EDG
#' @keywords internal
#' @noRd
hp_prop_values <- function(self) {
  own_prop_values(self, Hyperparameters)
} # /rtemis::hp_prop_values


# %% resolve_data_bounds ----
#' Resolve training-data dimensions referenced by `data_bound` declarations
#'
#' Every dimension is derived from `x` on each call, since each is a fact about
#' the data.
#'
#' @param x tabular data: Training data.
#' @param needed Character: Which dimensions to resolve. Only these are
#'   computed, so a caller declaring nothing feature-related may pass a bare
#'   vector; `features()` requires at least two columns. `resample()` passes
#'   only `n_cases`.
#' @param has_outcome Logical: If TRUE, `x` follows the supervised convention
#'   (the last column is the outcome, the rest are features). Pass FALSE for a
#'   frame that is already features-only, as the decomposition path does;
#'   with TRUE, the last feature would be treated as an outcome and excluded
#'   from every dimension.
#'
#' @return Named list with one element per requested `DATA_BOUNDS` entry.
#'   `n_classes` is NULL for regression, where the outcome has no levels, and
#'   also when `has_outcome` is FALSE.
#'
#' @author EDG
#' @keywords internal
#' @noRd
resolve_data_bounds <- function(x, needed = DATA_BOUNDS, has_outcome = TRUE) {
  out <- list()
  if ("n_cases" %in% needed) {
    out[["n_cases"]] <- NROW(x)
  }
  if ("n_classes" %in% needed) {
    y <- if (has_outcome) outcome(x) else NULL
    out[["n_classes"]] <- if (is.factor(y)) nlevels(y) else NULL
  }
  feature_bounds <- c("n_features", "feature_names", "numeric_feature_names")
  if (any(feature_bounds %in% needed)) {
    feats <- if (has_outcome) features(x) else x
    if ("n_features" %in% needed) {
      out[["n_features"]] <- NCOL(feats)
    }
    if ("feature_names" %in% needed) {
      out[["feature_names"]] <- names(feats)
    }
    if ("numeric_feature_names" %in% needed) {
      out[["numeric_feature_names"]] <- getnumericnames(feats)
    }
  }
  out
} # /rtemis::resolve_data_bounds


# %% check_data_bounds ----
#' Check all `data_bound` properties against the training data
#'
#' Engine behind the default `validate_hyperparameters()` method, and usable
#' with any config object whose properties carry `PropertySpec`s. Walks the
#' class's properties, and for each one declaring a `data_bound` (see
#' `DATA_BOUNDS` in 010_Props.R) checks the current value against the resolved
#' dimension:
#'
#' - scalar property: every value must be `<=` the dimension. Tunable
#'   hyperparameters hold their whole search space here, hence `any()`.
#' - `vector` property: `length(value)` must equal the dimension.
#' - a name bound (`NAME_BOUNDS`): values must be a subset of the named columns.
#'
#' Unset (NULL) values are skipped, as is `n_classes` in regression.
#'
#' @param config S7 object with `prop_*`-declared properties (a
#'   `Hyperparameters`, a `DecompositionConfig`, ...).
#' @param x tabular data: Training data.
#' @param has_outcome Logical: Whether `x` carries an outcome column; see
#'   `resolve_data_bounds()`.
#'
#' @return `config`, invisibly. Throws if any bound is violated.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_data_bounds <- function(config, x, has_outcome = TRUE) {
  bounds <- data_bound_props(S7_class(config))
  if (length(bounds) == 0L) {
    return(invisible(config))
  }
  dims <- resolve_data_bounds(x, unique(bounds), has_outcome = has_outcome)
  specs <- S7_class(config)@properties
  for (nm in names(bounds)) {
    # `prop()`, not `[[`: a config family's `[[` routes into its computed
    # payload list, which excludes properties declared on the family base.
    value <- prop(config, nm)
    if (is.null(value)) {
      next
    }
    bound <- bounds[[nm]]
    dim_value <- dims[[bound]]
    # n_classes is undefined for regression, where the declaration does not
    # apply.
    if (is.null(dim_value)) {
      next
    }
    # A domain holds one value per candidate, and the tuner may fit any of
    # them, so every candidate is checked before tuning starts.
    for (value in if (is_candidates(value)) value@candidates else list(value)) {
      if (bound %in% NAME_BOUNDS) {
        # `unlist()` because a name bound may sit on a container of vectors, such
        # as a map from group name to feature names; `setdiff()` on a list
        # compares each element's deparsed form against the column names.
        unknown <- setdiff(unlist(value, use.names = FALSE), dim_value)
        if (length(unknown) > 0L) {
          rtemis.core::abort(
            "`",
            nm,
            "` must name ",
            if (bound == "numeric_feature_names") "numeric " else "",
            "training features; not found: ",
            paste(unknown, collapse = ", "),
            ".",
            class = c("rtemis_value_error", "rtemis_input_error")
          )
        }
        next
      }
      fields <- get_spec_fields(specs[[nm]])
      is_vector <- !is.null(fields) && fields[["container"]] != "none"
      # A `broadcast` declaration admits a bare scalar in place of the whole
      # container, meaning "this value for every element", as the published
      # schema does (`oneOf: [number, array]`). A length check against the
      # dimension applies only to the array form: `CMeansConfig@weights`
      # broadcasts and defaults to the scalar 1.
      broadcast_scalar <- is_vector &&
        fields[["broadcast"]] &&
        length(value) == 1L
      if (is_vector) {
        # A broadcast scalar stands for a value per element, and its magnitude
        # is unrelated to the dimension: the scalar branch below would read a
        # case weight of 500 as "more than the 190 cases".
        if (!broadcast_scalar && length(value) != dim_value) {
          rtemis.core::abort(
            "`",
            nm,
            "` must have one value per ",
            DATA_BOUND_NOUN[[bound]],
            ": expected length ",
            dim_value,
            ", got ",
            length(value),
            ".",
            class = c("rtemis_length_error", "rtemis_input_error")
          )
        }
      } else if (any(value > dim_value)) {
        rtemis.core::abort(
          "`",
          nm,
          "` cannot be greater than the number of ",
          DATA_BOUND_NOUN_PLURAL[[bound]],
          " (",
          dim_value,
          "); got ",
          paste(unique(value[value > dim_value]), collapse = ", "),
          ".",
          class = c("rtemis_range_error", "rtemis_input_error")
        )
      }
    }
  }
  invisible(config)
} # /rtemis::check_data_bounds


# %% Hyperparameters ----
#' Hyperparameters
#'
#' @description
#' Abstract superclass for algorithm hyperparameters. Subclasses declare
#' each hyperparameter as a property (see the Architecture note at the top
#' of this file); this class contributes the run state and the computed,
#' spec-derived views.
#'
#' @field algorithm Character: Algorithm name (computed constant, overridden
#'   per subclass).
#' @field .tuned Integer: Backing store for `tuned`; NA = derive from values.
#' @field tuned Integer: Tuning status (computed; see TUNED_STATUS constants).
#' @field resampled Integer: Outer resampling status.
#' @field n_workers Integer: Number of workers to use for tuning.
#' @field variant Optional Character: Name of the `HyperparametersSet` member
#'   this came from. NULL when it did not come from a set.
#' @field hyperparameters Named list of hyperparameter values (computed from
#'   the subclass's properties; assignment routes back to the properties and
#'   validates).
#' @field tunable_hyperparameters Character: Names of tunable hyperparameters
#'   -- a vector of values is a search space.
#' @field fixed_hyperparameters Character: Names of fixed hyperparameters --
#'   settable by the user but not tunable. Arity is a separate axis: a fixed
#'   hyperparameter may itself be vector-valued.
#' @field constant_hyperparameters Character: Names of constant
#'   hyperparameters -- determined by the class and not settable.
#'
#' @author EDG
#' @keywords internal
#' @noRd
Hyperparameters <- schema_class(
  name = "Hyperparameters",
  package = "rtemis",
  abstract = TRUE,
  properties = list(
    algorithm = class_character,
    .tuned = new_property(class_integer, default = NA_integer_),
    tuned = new_property(
      class_integer,
      getter = function(self) {
        if (is.na(self@.tuned)) {
          get_tuned_status(self)
        } else {
          self@.tuned
        }
      }
    ),
    resampled = new_property(class_integer, default = 0L),
    n_workers = new_property(class_integer, default = 1L),
    # Which member of a `HyperparametersSet` this came from, or NULL when it did
    # not come from one. On the base class, so `hp_prop_names()` -- which reads a
    # subclass's *own* properties -- excludes it from the hyperparameter list and
    # from the schema, as it does for the three above.
    variant = NULL | class_character,
    hyperparameters = new_property(
      class_list,
      getter = function(self) {
        hp_prop_values(self)
      },
      setter = function(self, value) {
        route_config_assignment(
          self,
          Hyperparameters,
          value,
          label = self@algorithm,
          noun = "hyperparameter"
        )
      }
    ),
    tunable_hyperparameters = new_property(
      class_character,
      getter = function(self) {
        tunable_spec_names(S7_class(self))
      }
    ),
    fixed_hyperparameters = new_property(
      class_character,
      getter = function(self) {
        cls <- S7_class(self)
        setdiff(
          hp_prop_names(cls),
          c(tunable_spec_names(cls), constant_spec_names(cls))
        )
      }
    ),
    constant_hyperparameters = new_property(
      class_character,
      getter = function(self) constant_spec_names(S7_class(self))
    )
  ),
  publication = SchemaPublication(
    role = "family",
    slug = "hyperparameters",
    title = "rtemis Hyperparameters",
    description = "Language-independent algorithm hyperparameters: an algorithm name and its hyperparameters, validated per-algorithm against schema.rtemis.org/hyperparameters/<algorithm>/v1.",
    discriminator = "algorithm",
    discriminator_description = "Supervised-learning algorithm name.",
    order = 10L
  )
) # /rtemis::Hyperparameters


# %% validate_hyperparameters.Hyperparameters ----
#' Default hyperparameter validation against training data
#'
#' Checks every property declaring a `data_bound`. Algorithms whose constraints
#' the `data_bound` vocabulary covers need no method of their own.
#'
#' @param hyperparameters `Hyperparameters`: Hyperparameters to check.
#' @param x tabular data: Training data.
#'
#' @return `hyperparameters`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(validate_hyperparameters, Hyperparameters) <- function(
  hyperparameters,
  x
) {
  check_data_bounds(hyperparameters, x)
} # /rtemis::validate_hyperparameters.Hyperparameters


# %% abbrev_names ----
#' Name the first few and count the rest
#'
#' The leading names, then the count of the rest, for a class that declares
#' many hyperparameters.
#'
#' @param x Character: Names.
#' @param n Integer: How many to name.
#'
#' @return Character.
#'
#' @author EDG
#' @keywords internal
#' @noRd
abbrev_names <- function(x, n = 6L) {
  if (length(x) <= n) {
    return(x)
  }
  c(x[seq_len(n)], paste0("(+", length(x) - n, " more)"))
} # /rtemis::abbrev_names


# %% repr.Hyperparameters ----
#' Repr Hyperparameters
#'
#' repr method for Hyperparameters object.
#'
#' @param x `Hyperparameters` object.
#' @param pad Integer: Left padding for printed output.
#' @param maxlength Integer: Maximum length of items to show before truncating with ellipsis.
#'   `-1` means no limit.
#' @param limit Integer: Limit number of items to show. `-1` means no limit.
#' @param output_type Character {"ansi", "html", or "plain"}: Output type.
#'
#' @author EDG
#' @noRd
method(repr, Hyperparameters) <- function(
  x,
  pad = 0L,
  maxlength = -1L,
  limit = -1L,
  output_type = NULL
) {
  out <- repr_S7name(
    paste0(x@algorithm, "Hyperparameters"),
    pad = pad,
    output_type = output_type
  )
  # Select the display props explicitly: subclasses declare each
  # hyperparameter as its own property, which would otherwise print twice
  # (individually and inside `hyperparameters`).
  #
  # Unset hyperparameters are listed by name on one line, and the tunable and
  # fixed rosters are given as counts, so a class declaring its backend's whole
  # surface (LightGBM: 86 hyperparameters) prints compactly. Both remain
  # reachable with `$`.
  hyperparameters <- x@hyperparameters
  is_unset <- vapply(hyperparameters, is.null, logical(1L))
  display <- list(
    hyperparameters = hyperparameters[!is_unset],
    unset = abbrev_names(names(hyperparameters)[is_unset]),
    tunable_hyperparameters = length(x@tunable_hyperparameters),
    fixed_hyperparameters = length(x@fixed_hyperparameters),
    tuned = x@tuned,
    resampled = x@resampled,
    n_workers = x@n_workers
  )
  if (length(display[["unset"]]) == 0L) {
    display[["unset"]] <- NULL
  }
  out <- paste0(
    out,
    repr_ls(
      display,
      pad = pad,
      maxlength = maxlength,
      limit = limit,
      output_type = output_type
    )
  )
  if (x@tuned == TUNED_STATUS_TUNING) {
    out <- paste0(
      out,
      fmt(
        "\n  Hyperparameters are being tuned.\n",
        col = col_tuner,
        bold = TRUE,
        output_type = output_type
      )
    )
  } else if (x@tuned == TUNED_STATUS_NOT_TUNABLE) {
    out <- paste0(
      out,
      fmt(
        "\n  No hyperparameters are tunable.\n",
        col = col_tuner,
        bold = TRUE,
        output_type = output_type
      )
    )
  } else if (x@tuned == TUNED_STATUS_UNTUNED) {
    need_tuning <- names(get_hyperparams_need_tuning(x))
    out <- paste0(
      out,
      fmt(
        paste0(
          "\n  ",
          ngettext(length(need_tuning), "Hyperparameter ", "Hyperparameters "),
          oxfordcomma(
            need_tuning
          ),
          ngettext(length(need_tuning), " needs ", " need "),
          "tuning.\n"
        ),
        col = col_tuner,
        bold = TRUE,
        output_type = output_type
      )
    )
  } else if (x@tuned == TUNED_STATUS_NO_SEARCH_VALUES) {
    out <- paste0(
      out,
      fmt(
        "\n  No search values defined for tunable hyperparameters.\n",
        col = col_tuner,
        bold = TRUE,
        output_type = output_type
      )
    )
  } else if (x@tuned == TUNED_STATUS_TUNED) {
    out <- paste0(
      out,
      fmt(
        "\n  Hyperparameters are tuned.\n",
        col = col_tuner,
        bold = TRUE,
        output_type = output_type
      )
    )
  }
  out
} # /rtemis::repr.Hyperparameters


# %% print.Hyperparameters ----
method(print, Hyperparameters) <- function(x, output_type = NULL, ...) {
  cat(repr(x, output_type = output_type))
  invisible(x)
} # /rtemis::print.Hyperparameters


# %% serializable_props.Hyperparameters ----
# A serialized config is `algorithm` plus the settings as its siblings,
# which is what `.list_to_Hyperparameters()` consumes and what the
# hyperparameters schema describes, so `{"algorithm": "Ranger"}` is Ranger with
# every default. Everything else on the object is either derived from the specs
# (`tunable_`/`fixed_hyperparameters`) or run state set during training
# (`tuned`, `resampled`, `n_workers`), so it is reconstructed on read.
method(serializable_props, Hyperparameters) <- function(x) {
  dispatched_props(x, Hyperparameters, "algorithm")
} # /rtemis::serializable_props.Hyperparameters


# %% is_tuned.Hyperparameters ----
method(is_tuned, Hyperparameters) <- function(x) {
  x@tuned == TUNED_STATUS_TUNED
} # /is_tuned.Hyperparameters


# %% get_tuned_status.Hyperparameters ----
#' Derive tuning status from current values
#'
#' Spec-driven: any tunable hyperparameter with more than one value (search
#' values), or any hyperparameter declared `tune_on_null` that is unset,
#' means "needs tuning".
#'
#' @keywords internal
#' @noRd
method(get_tuned_status, Hyperparameters) <- function(x) {
  tunable <- x@tunable_hyperparameters
  if (length(tunable) == 0L) {
    return(TUNED_STATUS_NOT_TUNABLE)
  }
  values <- x@hyperparameters
  # A search space is a `HyperparameterCandidates`, never a value that happens to
  # have several elements: `hidden_units = c(12L, 6L, 2L)` is one architecture.
  if (any(vapply(values[tunable], is_candidates, logical(1L)))) {
    return(TUNED_STATUS_UNTUNED)
  }
  null_tune <- vapply(
    tune_on_null_spec_names(S7_class(x)),
    function(nm) is.null(values[[nm]]),
    logical(1L)
  )
  if (any(null_tune)) {
    return(TUNED_STATUS_UNTUNED)
  }
  TUNED_STATUS_NO_SEARCH_VALUES
} # /rtemis::get_tuned_status.Hyperparameters


# %% .update_hyperparameters ----
#' Set hyperparameter values on a Hyperparameters object
#'
#' Shared engine for the `update()` methods. A tuning-grid row holds NA for a
#' hyperparameter it leaves unset: one an `applies_when` gate excludes, one left
#' to the backend (`tune_on_null`), or one the member of a set does not set.
#' Each is set as NULL.
#'
#' The values are applied as one transaction, so the class validator sees the
#' finished object. A combination from a conditional grid passes through
#' intermediate states that are invalid on their own: raising
#' `smoothness_orders` above 0 while `reduce_basis` still holds its search value
#' is one.
#'
#' @param object `Hyperparameters` object.
#' @param hyperparameters Named list of values to set.
#' @param tuned Integer or NULL: Tuning status to set; NULL re-derives from
#'   the updated values.
#'
#' @return Updated `Hyperparameters` object.
#'
#' @author EDG
#' @keywords internal
#' @noRd
.update_hyperparameters <- function(object, hyperparameters, tuned) {
  settable <- hp_prop_names(S7_class(object))
  values <- list()
  for (hp in names(hyperparameters)) {
    if (!hp %in% settable) {
      rtemis.core::abort(
        "Unknown ",
        object@algorithm,
        " hyperparameter '",
        hp,
        "'.",
        class = "rtemis_input_error"
      )
    }
    value <- hyperparameters[[hp]]
    if (length(value) == 1L && is.na(value)) {
      value <- NULL
    }
    # Single-bracket assignment keeps a NULL as an element of the list, which
    # is the value a closed gate sets.
    values[hp] <- list(value)
  }
  if (length(values) > 0L) {
    props(object) <- values
  }
  object@.tuned <- if (is.null(tuned)) NA_integer_ else tuned
  object
} # /rtemis::.update_hyperparameters


# %% update.Hyperparameters ----
#' Update Hyperparameters
#'
#' @param object `Hyperparameters` object.
#' @param hyperparameters Named list of algorithm hyperparameter values.
#' @param tuned Integer or NULL: Tuning status; NULL re-derives it.
#'
#' @author EDG
#' @keywords internal
#' @noRd
method(update, Hyperparameters) <- function(
  object,
  hyperparameters,
  tuned = NULL,
  ...
) {
  .update_hyperparameters(object, hyperparameters, tuned)
} # /rtemis::update.Hyperparameters


# %% freeze.Hyperparameters ----
method(freeze, Hyperparameters) <- function(x) {
  x@.tuned <- TUNED_STATUS_NO_SEARCH_VALUES
  x
} # /rtemis::freeze.Hyperparameters


# %% lock.Hyperparameters ----
method(lock, Hyperparameters) <- function(x) {
  x@.tuned <- TUNED_STATUS_TUNED
  x
} # /rtemis::lock.Hyperparameters


# %% `$`.Hyperparameters ----
# Make Hyperparameters@hyperparameters@name `$`-accessible
method(`$`, Hyperparameters) <- function(x, name) {
  x@hyperparameters[[name]]
}


# %% `.DollarNames`.Hyperparameters ----
# `$`-autocomplete Hyperparameters@hyperparameters
method(`.DollarNames`, Hyperparameters) <- function(x, pattern = "") {
  all_names <- names(x@hyperparameters)
  grep(pattern, all_names, value = TRUE)
}


# %% `[[`.Hyperparameters ----
# Make Hyperparameters@hyperparameters@name `[[`-accessible
method(`[[`, Hyperparameters) <- function(x, name) {
  x@hyperparameters[[name]]
}


# %% needs_tuning.Hyperparameters ----
method(needs_tuning, Hyperparameters) <- function(x) {
  x@tuned == TUNED_STATUS_UNTUNED
} # /rtemis::needs_tuning.Hyperparameters


# %% training_device.Hyperparameters ----
#' Returns NULL: the algorithm runs on the CPU.
#'
#' @keywords internal
#' @noRd
method(training_device, Hyperparameters) <- function(x, requested = NULL) {
  NULL
} # /rtemis::training_device.Hyperparameters


# %% get_hyperparams_need_tuning.Hyperparameters ----
#' Get hyperparameters that need tuning.
#'
#' Tunable hyperparameters with more than one value (search values), plus any
#' hyperparameter declared `tune_on_null` that is unset, as a NULL entry.
#'
#' @keywords internal
#' @noRd
method(get_hyperparams_need_tuning, Hyperparameters) <- function(x) {
  # -> list
  values <- x@hyperparameters
  tunable <- x@tunable_hyperparameters
  out <- values[tunable[vapply(values[tunable], is_candidates, logical(1L))]]
  for (nm in tune_on_null_spec_names(S7_class(x))) {
    if (is.null(values[[nm]])) {
      out <- c(out, stats::setNames(list(NULL), nm))
    }
  }
  out
} # /get_hyperparams_need_tuning.Hyperparameters


# %% gate_tuning_grid ----
#' Apply `applies_when` gates to an expanded tuning grid
#'
#' Sets a gated hyperparameter to NA -- which `.update_hyperparameters()` reads
#' back as NULL -- in the rows whose gating values do not put it in effect, then
#' collapses the rows that this makes identical.
#'
#' A gated hyperparameter held at a single value is absent from the expansion
#' and is added as a column here, so that it too can be dropped from the rows
#' that cannot use it. A gate whose gating hyperparameters are all held at
#' single values is constant across the grid and `check_applies_when()` has
#' already settled it at construction.
#'
#' NA keeps a numeric column numeric. A closed row also sets the hyperparameter's
#' pending mask, where the grid has one, to FALSE: the backend selects nothing
#' for a hyperparameter that does not apply.
#'
#' @param grid data.frame: The expanded cross product of the search values.
#' @param object `Hyperparameters` object the grid was expanded from.
#'
#' @return data.frame: The gated, deduplicated grid.
#'
#' @author EDG
#' @keywords internal
#' @noRd
gate_tuning_grid <- function(grid, object) {
  cls <- S7_class(object)
  for (nm in applies_when_spec_names(cls)) {
    value <- prop(object, nm)
    if (is.null(value)) {
      next
    }
    gate <- get_spec_fields(cls@properties[[nm]])[["applies_when"]]
    if (!any(names(gate) %in% names(grid))) {
      next
    }
    if (!nm %in% names(grid)) {
      grid[[nm]] <- value
    }
    closed <- logical(NROW(grid))
    for (gate_name in names(gate)) {
      gate_values <- if (gate_name %in% names(grid)) {
        grid[[gate_name]]
      } else {
        prop(object, gate_name)
      }
      closed <- closed | !(gate_values %in% gate[[gate_name]])
    }
    grid[[nm]][closed] <- NA
    mask <- pending_column(nm)
    if (mask %in% names(grid)) {
      grid[[mask]][closed] <- FALSE
    }
  }
  grid <- unique(grid)
  rownames(grid) <- NULL
  grid
} # /rtemis::gate_tuning_grid


# %% tuning_grid.Hyperparameters ----
#' @author EDG
#' @keywords internal
#' @noRd
method(tuning_grid, Hyperparameters) <- function(x) {
  grid_params <- get_hyperparams_need_tuning(x)
  if (length(grid_params) == 0L) {
    return(NULL)
  }
  # A domain is unwrapped into the candidates themselves: a scalar
  # hyperparameter's back into a vector, the shape `expand.grid()` and the
  # grid readers take, and a vector-valued one's into a
  # list, so that one grid cell holds one whole value. The declaration decides
  # which form applies. A NULL entry is a `tune_on_null` hyperparameter the
  # backend selects in each fit: its column holds NA of the declared type, and
  # its pending mask marks the rows whose value the search collects.
  specs <- S7_class(x)@properties
  pending <- names(grid_params)[vapply(grid_params, is.null, logical(1L))]
  grid_params <- stats::setNames(
    lapply(names(grid_params), function(nm) {
      value <- grid_params[[nm]]
      fields <- get_spec_fields(specs[[nm]])
      if (is.null(value)) {
        return(typed_missing(fields[["type"]]))
      }
      if (!is_candidates(value)) {
        return(value)
      }
      if (!is.null(fields) && fields[["container"]] != "none") {
        value@candidates
      } else {
        unlist(value@candidates, use.names = FALSE)
      }
    }),
    names(grid_params)
  )
  grid <- expand.grid(grid_params, stringsAsFactors = FALSE)
  for (nm in pending) {
    grid[[pending_column(nm)]] <- TRUE
  }
  gate_tuning_grid(grid, x)
} # /rtemis::tuning_grid.Hyperparameters


# %% PENDING_COLUMN_PREFIX ----
PENDING_COLUMN_PREFIX <- ".pending_"


# %% pending_column ----
#' Name of the pending mask of a hyperparameter in a tuning grid
#'
#' The logical column `.pending_<name>` is TRUE in the rows that leave the
#' `tune_on_null` hyperparameter `name` to the backend, which selects it in
#' each fit. `tune_GridSearch()` fills those rows with the aggregate of the
#' selected values and drops the mask. The leading dot marks a bookkeeping
#' column, as in `.variant`.
#'
#' @param name Character: Hyperparameter name.
#'
#' @return Character: Column name.
#'
#' @author EDG
#' @keywords internal
#' @noRd
pending_column <- function(name) {
  paste0(PENDING_COLUMN_PREFIX, name)
} # /rtemis::pending_column


# %% is_pending_column ----
#' Test column names for pending masks
#'
#' @param names Character: Column names.
#'
#' @return Logical, one element per name.
#'
#' @author EDG
#' @keywords internal
#' @noRd
is_pending_column <- function(names) {
  startsWith(names, PENDING_COLUMN_PREFIX)
} # /rtemis::is_pending_column


# %% typed_missing ----
#' Missing value of a declared scalar type
#'
#' @param type Character: Declared JSON type, `"integer"` or `"number"`.
#'
#' @return `NA_integer_` or `NA_real_`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
typed_missing <- function(type) {
  switch(
    type,
    integer = NA_integer_,
    number = NA_real_,
    rtemis.core::abort(
      "A tune_on_null hyperparameter is an integer or a number, not '",
      type,
      "'.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  )
} # /rtemis::typed_missing


# %% grid_row_values ----
#' One tuning-grid row as hyperparameter values
#'
#' A container tunable's candidates are a list column, one grid cell holding
#' one whole value such as an entire architecture, so `as.list()` over the row
#' leaves that value inside a one-element list; this unwraps it. Every other
#' column is atomic. Both readers of a grid row, the fitted cell and the
#' reported winning combination, call this function.
#'
#' @param grid data.frame: The tuning grid.
#' @param index Integer: Row to read.
#' @param columns Columns to read, as any `[` subscript.
#'
#' @return Named list of hyperparameter values.
#'
#' @author EDG
#' @keywords internal
#' @noRd
grid_row_values <- function(grid, index, columns = TRUE) {
  values <- as.list(grid[index, columns, drop = FALSE])
  lapply(values, function(value) {
    if (is.list(value) && length(value) == 1L) value[[1L]] else value
  })
} # /rtemis::grid_row_values


# %% get_hyperparams.(Hyperparameters, class_character) ----
method(get_hyperparams, list(Hyperparameters, class_character)) <- function(
  x,
  param_names
) {
  sapply(param_names, function(p) x@hyperparameters[p], USE.NAMES = FALSE)
} # /rtemis::get_hyperparams.Hyperparameters


# %% GLMHyperparameters ----
#' @title GLMHyperparameters
#'
#' @description
#' Hyperparameters subclass for GLM.
#'
#' @author EDG
#' @keywords internal
#' @noRd
GLMHyperparameters <- schema_class(
  name = "GLMHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("GLM"),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    )
  ),
  reporting = list(primary = character()),
  publication = SchemaPublication(
    role = "leaf",
    description = "GLM (generalized linear model).",
    order = 1L
  )
) # /rtemis::GLMHyperparameters


# %% setup_GLM ----
#' Setup GLM Hyperparameters
#'
#' Setup hyperparameters for GLM training.
#'
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return GLMHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' glm_hyperparams <- setup_GLM(ifw = TRUE)
#' glm_hyperparams
setup_GLM <- function(ifw = FALSE) {
  apply_setup_defaults(GLMHyperparameters)
  GLMHyperparameters(ifw = ifw)
} # /rtemis::setup_GLM


# %% GAMHyperparameters ----
#' @title GAMHyperparameters
#'
#' @description
#' Hyperparameters subclass for GAM.
#'
#' @author EDG
#' @keywords internal
#' @noRd
GAMHyperparameters <- schema_class(
  name = "GAMHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("GAM"),
    k = prop_integer(
      5L,
      min = 1L,
      tunable = TRUE,
      description = "Number of knots."
    ),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    )
  ),
  reporting = list(primary = c("k")),
  publication = SchemaPublication(
    role = "leaf",
    description = "GAM (generalized additive model).",
    order = 2L
  )
) # /rtemis::GAMHyperparameters


# %% setup_GAM ----
#' Setup GAM Hyperparameters
#'
#' Setup hyperparameters for GAM training.
#'
#' Get more information from [mgcv::gam].
#'
#' @param k (Tunable) Integer [1, Inf): Number of knots.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return GAMHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' gam_hyperparams <- setup_GAM(k = 5L, ifw = FALSE)
#' gam_hyperparams
setup_GAM <- function(k = 5L, ifw = FALSE) {
  apply_setup_defaults(GAMHyperparameters)
  k <- clean_posint(k)
  GAMHyperparameters(k = k, ifw = ifw)
} # /rtemis::setup_GAM


# %% MARSHyperparameters ----
#' @title MARSHyperparameters
#'
#' @description
#' Hyperparameters subclass for MARS.
#'
#' `degree` sets how many features may interact in a term, and `nprune` how
#' many terms remain after pruning.
#'
#' `earth` cross-validates internally when `nfold` is greater than 1, which is
#' what `pmethod = "cv"` selects the number of terms with. This is separate
#' from tuning `nprune` through `train()`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
MARSHyperparameters <- schema_class(
  name = "MARSHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("MARS"),
    degree = prop_integer(
      1L,
      min = 1L,
      tunable = TRUE,
      description = "Maximum degree of interaction. 1 builds an additive model with no interaction terms."
    ),
    penalty = prop_float(
      NULL,
      min = -1,
      nullable = TRUE,
      tunable = TRUE,
      description = "Generalized Cross Validation penalty per knot. Unset uses 3 when degree is greater than 1 and 2 otherwise. A value of 0 penalizes terms but not knots, and -1 removes the penalty."
    ),
    nk = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      tunable = TRUE,
      description = "Maximum number of terms, including the intercept, created by the forward pass. Unset lets earth derive it from the number of features."
    ),
    nprune = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      tunable = TRUE,
      description = "Maximum number of terms, including the intercept, retained after pruning. Unset places no cap on the terms retained, which pruning still selects by pmethod."
    ),
    thresh = prop_float(
      0.001,
      min = 0,
      exclusive_max = 1,
      tunable = TRUE,
      description = "Forward pass stopping threshold: stop once adding a term changes R-squared by less than this."
    ),
    minspan = prop_integer(
      0L,
      tunable = TRUE,
      description = "Minimum number of observations between knots. 0 derives the value internally, and a negative value instead sets the maximum number of equally spaced knots per feature."
    ),
    endspan = prop_integer(
      0L,
      min = 0L,
      tunable = TRUE,
      description = "Minimum number of observations before the first and after the final knot. 0 derives the value internally."
    ),
    newvar_penalty = prop_float(
      0,
      min = 0,
      tunable = TRUE,
      description = "Penalty for adding a feature not already in the model during the forward pass. 0 applies no penalty; useful values typically range from 0.01 to 0.2."
    ),
    fast_k = prop_integer(
      20L,
      min = 0L,
      tunable = TRUE,
      description = "Maximum number of parent terms considered at each step of the forward pass. 0 disables Fast MARS, which is slower but builds a better model."
    ),
    pmethod = prop_string(
      "backward",
      enum = c("backward", "none", "exhaustive", "forward", "seqrep", "cv"),
      description = "Pruning method. \"cv\" selects the number of terms by cross-validation and requires nfold. Multiclass classification allows only \"backward\" and \"none\"."
    ),
    nfold = prop_integer(
      0L,
      min = 0L,
      data_bound = "n_cases",
      description = "Number of cross-validation folds used to estimate out-of-fold R-squared. 0 disables cross-validation."
    ),
    ncross = prop_integer(
      1L,
      min = 1L,
      description = "Number of times the nfold cross-validation is repeated. Applies only when nfold is greater than 1."
    ),
    stratify = prop_boolean(
      TRUE,
      description = "Stratify the cross-validation folds on the outcome. Applies only when nfold is greater than 1."
    ),
    fast_beta = prop_float(
      1,
      min = 0,
      max = 1,
      description = "Fast MARS aging coefficient. 0 sometimes gives better results."
    ),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    )
  ),
  rules = list(ForbidTogether(
    id = "mars.cv-folds",
    message = 'pmethod "cv" requires nfold to be at least 2.',
    conditions = list(
      SchemaPredicate(property = "pmethod", equals = "cv"),
      SchemaPredicate(property = "nfold", maximum = 1)
    )
  )),
  reporting = list(primary = c("degree", "penalty", "nk", "nprune")),
  publication = SchemaPublication(
    role = "leaf",
    description = "Multivariate Adaptive Regression Splines (earth).",
    order = 6L
  )
) # /rtemis::MARSHyperparameters


# %% setup_MARS ----
#' Setup MARS Hyperparameters
#'
#' Setup hyperparameters for Multivariate Adaptive Regression Splines training.
#'
#' Get more information from [earth::earth].
#'
#' `get_varimp()` returns earth's three importance criteria, in this order:
#' `importance` (the GCV criterion), `rss` (the RSS criterion), and
#' `subset_proportion` (the fraction of pruning subsets that retain the
#' feature). See `varimp_super` in `train_MARS.R` for how each is derived.
#'
#' @param degree (Tunable) Integer [1, Inf): Maximum degree of interaction. 1 builds an additive model with no interaction terms.
#' @param penalty (Tunable) Optional Numeric [-1, Inf): Generalized Cross Validation penalty per knot. NULL uses 3 when `degree` is greater than 1 and 2 otherwise.
#' @param nk (Tunable) Optional Integer [1, Inf): Maximum number of terms, including the intercept, created by the forward pass. NULL lets earth derive it from the number of features.
#' @param nprune (Tunable) Optional Integer [1, Inf): Maximum number of terms, including the intercept, retained after pruning. NULL places no cap on the terms retained, which pruning still selects by `pmethod`.
#' @param thresh (Tunable) Numeric [0, 1): Forward pass stopping threshold: stop once adding a term changes R-squared by less than this.
#' @param minspan (Tunable) Integer (-Inf, Inf): Minimum number of observations between knots. 0 derives the value internally, and a negative value instead sets the maximum number of equally spaced knots per feature.
#' @param endspan (Tunable) Integer [0, Inf): Minimum number of observations before the first and after the final knot. 0 derives the value internally.
#' @param newvar_penalty (Tunable) Numeric [0, Inf): Penalty for adding a feature not already in the model during the forward pass.
#' @param fast_k (Tunable) Integer [0, Inf): Maximum number of parent terms considered at each step of the forward pass. 0 disables Fast MARS.
#' @param pmethod Character \{"backward", "none", "exhaustive", "forward", "seqrep", "cv"\}: Pruning method. "cv" requires `nfold`. Multiclass classification allows only "backward" and "none".
#' @param nfold Integer [0, Inf): Number of cross-validation folds used to estimate out-of-fold R-squared. 0 disables cross-validation.
#' @param ncross Integer [1, Inf): Number of times the `nfold` cross-validation is repeated.
#' @param stratify Logical: If TRUE, stratify the cross-validation folds on the outcome.
#' @param fast_beta Numeric \[0, 1\]: Fast MARS aging coefficient.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return MARSHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' mars_hyperparams <- setup_MARS(degree = 2L, nprune = 10L)
#' mars_hyperparams
setup_MARS <- function(
  # tunable
  degree = 1L,
  penalty = NULL,
  nk = NULL,
  nprune = NULL,
  thresh = 0.001,
  minspan = 0L,
  endspan = 0L,
  newvar_penalty = 0,
  fast_k = 20L,
  # fixed
  pmethod = "backward",
  nfold = 0L,
  ncross = 1L,
  stratify = TRUE,
  fast_beta = 1,
  ifw = FALSE
) {
  apply_setup_defaults(MARSHyperparameters)
  degree <- clean_posint(degree)
  nk <- clean_posint(nk)
  nprune <- clean_posint(nprune)
  minspan <- clean_int(minspan)
  endspan <- clean_int(endspan)
  fast_k <- clean_int(fast_k)
  nfold <- clean_int(nfold)
  ncross <- clean_posint(ncross)
  MARSHyperparameters(
    degree = degree,
    penalty = penalty,
    nk = nk,
    nprune = nprune,
    thresh = thresh,
    minspan = minspan,
    endspan = endspan,
    newvar_penalty = newvar_penalty,
    fast_k = fast_k,
    pmethod = pmethod,
    nfold = nfold,
    ncross = ncross,
    stratify = stratify,
    fast_beta = fast_beta,
    ifw = ifw
  )
} # /rtemis::setup_MARS


# %% CARTHyperparameters ----
#' @title CARTHyperparameters
#'
#' @description
#' Hyperparameters subclass for CART.
#'
#' @author EDG
#' @keywords internal
#' @noRd
CARTHyperparameters <- schema_class(
  name = "CARTHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("CART"),
    cp = prop_float(
      0.01,
      min = 0,
      tunable = TRUE,
      description = "Complexity parameter."
    ),
    maxdepth = prop_integer(
      20L,
      min = 1L,
      max = 30L,
      tunable = TRUE,
      description = "Maximum depth of tree (rpart limit: 30)."
    ),
    minsplit = prop_integer(
      2L,
      min = 1L,
      tunable = TRUE,
      description = "Minimum number of observations in a node to attempt a split."
    ),
    minbucket = prop_integer(
      1L,
      min = 1L,
      tunable = TRUE,
      description = "Minimum number of observations in a terminal node."
    ),
    prune_cp = prop_float(
      NULL,
      min = 0,
      nullable = TRUE,
      tunable = TRUE,
      description = "Complexity for cost-complexity pruning after the tree is built. Unset prunes nothing after the tree is built."
    ),
    method = prop_string(
      "auto",
      enum = c("auto", "anova", "class", "poisson", "exp"),
      description = "Splitting method. auto = set from outcome type."
    ),
    model = prop_boolean(
      TRUE,
      description = "Keep a copy of the model frame in the result."
    ),
    maxcompete = prop_integer(
      4L,
      min = 0L,
      description = "Number of competitor splits retained in the output."
    ),
    maxsurrogate = prop_integer(
      5L,
      min = 0L,
      description = "Number of surrogate splits retained in the output."
    ),
    usesurrogate = prop_integer(
      2L,
      min = 0L,
      max = 2L,
      description = "How to use surrogates in the splitting process."
    ),
    surrogatestyle = prop_integer(
      0L,
      min = 0L,
      max = 1L,
      description = "Controls the selection of the best surrogate."
    ),
    xval = prop_integer(
      0L,
      min = 0L,
      description = "Number of rpart-internal cross-validation folds."
    ),
    cost = prop_float(
      NULL,
      exclusive_min = 0,
      nullable = TRUE,
      vector = TRUE,
      data_bound = "n_features",
      description = "Cost of each feature: a split's improvement is divided by its feature's cost. Unset uses 1 for every feature."
    ),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    )
  ),
  reporting = list(
    primary = c(
      "cp",
      "maxdepth",
      "minsplit",
      "minbucket",
      "prune_cp"
    )
  ),
  publication = SchemaPublication(
    role = "leaf",
    description = "CART decision tree (rpart).",
    order = 9L
  )
) # /rtemis::CARTHyperparameters


# %% setup_CART ----
#' Setup CART Hyperparameters
#'
#' Setup hyperparameters for CART training.
#'
#' Get more information from [rpart::rpart] and [rpart::rpart.control].
#'
#' For a survival outcome, `method = "auto"` fits an exponential survival tree, whose leaves
#' estimate an event rate relative to the whole sample.
#'
#' @param cp (Tunable) Numeric [0, Inf): Complexity parameter.
#' @param maxdepth (Tunable) Integer \[1, 30\]: Maximum depth of tree.
#' @param minsplit (Tunable) Integer [1, Inf): Minimum number of observations in a node to split.
#' @param minbucket (Tunable) Integer [1, Inf): Minimum number of observations in a terminal node.
#' @param prune_cp (Tunable) Optional Numeric [0, Inf): Complexity for cost-complexity pruning after tree is built. NULL prunes nothing after the tree is built.
#' @param method Character \{"auto", "anova", "class", "poisson", "exp"\}: Splitting method.
#' @param model Logical: If TRUE, keep a copy of the model frame.
#' @param maxcompete Integer [0, Inf): Maximum number of competitive splits.
#' @param maxsurrogate Integer [0, Inf): Maximum number of surrogate splits.
#' @param usesurrogate Integer \[0, 2\]: Number of surrogate splits to use.
#' @param surrogatestyle Integer \[0, 1\]: Type of surrogate splits.
#' @param xval Integer [0, Inf): Number of cross-validation folds.
#' @param cost Optional Numeric (0, Inf) vector: One for each feature. NULL uses 1 for every feature.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return CARTHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' cart_hyperparams <- setup_CART(cp = 0.01, maxdepth = 10L, ifw = TRUE)
#' cart_hyperparams
setup_CART <- function(
  # tunable
  cp = 0.01,
  maxdepth = 20L,
  minsplit = 2L,
  minbucket = 1L, # round(minsplit / 3),
  prune_cp = NULL,
  # fixed
  method = "auto",
  model = TRUE,
  maxcompete = 4L,
  maxsurrogate = 5L,
  usesurrogate = 2L,
  surrogatestyle = 0L,
  xval = 0L,
  cost = NULL,
  ifw = FALSE
) {
  apply_setup_defaults(CARTHyperparameters)
  maxdepth <- clean_int(maxdepth)
  minsplit <- clean_int(minsplit)
  minbucket <- clean_int(minbucket)
  maxcompete <- clean_int(maxcompete)
  maxsurrogate <- clean_int(maxsurrogate)
  usesurrogate <- clean_int(usesurrogate)
  surrogatestyle <- clean_int(surrogatestyle)
  xval <- clean_int(xval)
  CARTHyperparameters(
    cp = cp,
    maxdepth = maxdepth,
    minsplit = minsplit,
    minbucket = minbucket,
    prune_cp = prune_cp,
    method = method,
    model = model,
    maxcompete = maxcompete,
    maxsurrogate = maxsurrogate,
    usesurrogate = usesurrogate,
    surrogatestyle = surrogatestyle,
    xval = xval,
    cost = cost,
    ifw = ifw
  )
} # /rtemis::setup_CART


# %% GLMTreeHyperparameters ----
#' @title GLMTreeHyperparameters
#'
#' @description
#' Hyperparameters subclass for GLMTree, model-based recursive partitioning.
#'
#' Two properties are rtemis properties: `regressors` names the features
#' entering each leaf's model, `partitioning_variables` names those the tree may
#' split on. `partykit` expresses both through a two-part formula, which rtemis
#' builds from them.
#'
#' The rest are `mob_control()` settings, under their own names.
#'
#' @author EDG
#' @keywords internal
#' @noRd
GLMTreeHyperparameters <- schema_class(
  name = "GLMTreeHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("GLMTree"),
    # Model and partition ----
    regressors = prop_string(
      NULL,
      nullable = TRUE,
      vector = TRUE,
      data_bound = "feature_names",
      description = "Features entering the linear model in each leaf. Unset uses every feature."
    ),
    partitioning_variables = prop_string(
      NULL,
      nullable = TRUE,
      vector = TRUE,
      data_bound = "feature_names",
      description = "Features the tree may split on. Unset uses every feature."
    ),
    # Splitting ----
    alpha = prop_float(
      0.05,
      exclusive_min = 0,
      max = 1,
      tunable = TRUE,
      description = "Significance level a parameter-instability test must reach before a node is split."
    ),
    bonferroni = prop_boolean(
      TRUE,
      description = "Bonferroni-adjust the test p-values for the number of partitioning variables."
    ),
    minsize = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      tunable = TRUE,
      data_bound = "n_cases",
      description = "Fewest cases a node may hold. Unset uses ten times the number of parameters in a leaf's model, which scales with the number of regressors and can forbid splitting entirely on a wide design."
    ),
    maxdepth = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      tunable = TRUE,
      description = "Deepest the tree may grow. Unset means unlimited."
    ),
    mtry = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      tunable = TRUE,
      data_bound = "n_features",
      description = "Partitioning variables sampled at each node. Unset tests every one."
    ),
    trim = prop_float(
      0.1,
      min = 0,
      tunable = TRUE,
      description = "Trimming for the split-point search: a fraction of cases below 1, a count at or above it."
    ),
    breakties = prop_boolean(
      FALSE,
      description = "Break ties in numeric partitioning variables by adding noise."
    ),
    prune = prop_string(
      NULL,
      enum = c("AIC", "BIC"),
      nullable = TRUE,
      tunable = TRUE,
      description = "Post-prune the grown tree by an information criterion. Unset keeps every split the tests admitted."
    ),
    restart = prop_boolean(
      TRUE,
      description = "Restart each leaf's model from scratch rather than from its parent's fit."
    ),
    dfsplit = prop_boolean(
      TRUE,
      description = "Count each split against the degrees of freedom when pruning."
    ),
    numsplit = prop_string(
      "left",
      enum = c("left", "center"),
      tunable = TRUE,
      description = "Where a numeric split is placed: at the last value of the left branch, or midway between it and the next."
    ),
    catsplit = prop_string(
      "binary",
      enum = c("binary", "multiway"),
      tunable = TRUE,
      description = "How a categorical variable is split: into two groups of levels, or one branch per level."
    ),
    ordinal = prop_string(
      "chisq",
      enum = c("chisq", "max", "L2"),
      tunable = TRUE,
      description = "Test statistic for an ordered partitioning variable."
    ),
    vcov = prop_string(
      "opg",
      enum = c("opg", "info", "sandwich"),
      description = "Covariance estimator the instability test is built on."
    ),
    nrep = prop_integer(
      10000L,
      min = 1L,
      description = "Simulation replicates for the p-value of an ordinal split statistic."
    ),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    )
  ),
  reporting = list(primary = c("alpha", "minsize", "maxdepth")),
  publication = SchemaPublication(
    role = "leaf",
    description = "Model-Based Recursive Partitioning: a tree with a GLM in each leaf.",
    order = 4L
  )
) # /rtemis::GLMTreeHyperparameters


# %% setup_GLMTree ----
#' Setup GLMTree Hyperparameters
#'
#' Setup hyperparameters for GLMTree: model-based recursive partitioning, a tree
#' carrying a generalized linear model in each leaf.
#'
#' @details
#' Where a decision tree predicts a constant in each leaf, a GLMTree fits a
#' regression there, so the model reads as "in this subgroup, these are the
#' coefficients". `partykit::lmtree()` fits a regression, `partykit::glmtree()`
#' a binary logistic one; rtemis selects between them from the outcome.
#'
#' @section How it splits:
#' A node is split when a parameter-instability test, a structural change
#' test at significance level `alpha`, rejects constancy of its model's
#' coefficients across a candidate partitioning variable. Consequences:
#'
#' \describe{
#'   \item{It has a hypothesis-testing foundation}{Splits carry p-values, and
#'     `alpha` is a significance level with a direct interpretation.}
#'   \item{It detects a slope change with no shift in the mean}{A tree that
#'     splits on the response mean does not.}
#'   \item{It needs statistical power}{With few cases, many partitioning
#'     variables, or both, the tests do not reach `alpha` and the tree does not
#'     split at all -- returning a single global model.}
#' }
#'
#' @section When it will not split, check `minsize` before `alpha`:
#' The default `minsize` is **ten times the number of parameters in a leaf's
#' model**, and that scales with the number of regressors. A split has to leave
#' `minsize` cases on each side, so with `p` regressors no split is possible
#' below `n = 20 * (p + 1)`: 420 cases at 20 regressors, for any `alpha`. On a
#' wide design, a single-leaf tree results from this bound rather than from
#' `alpha`. Set `minsize` directly, or narrow `regressors`.
#'
#' `regressors` and `partitioning_variables` are set independently: the model
#' in each leaf may use features other than those the tree splits on. Both
#' default to every feature.
#'
#' @section Interpretability:
#' Every leaf carries a full model over `regressors`, with no selection or
#' shrinkage: one coefficient per regressor. Restrict `regressors` to reduce
#' the number of coefficients.
#'
#' @section What it does not provide:
#' `partykit` provides variable importance for `cforest` and for constant-fit
#' trees, not for a model-based tree. `get_varimp()` returns NULL;
#' `get_varimp(explain(mod, newdata))` returns a per-feature measure.
#'
#' @param regressors Optional Character vector: Features entering the linear model in each leaf. NULL uses every feature.
#' @param partitioning_variables Optional Character vector: Features the tree may split on. NULL uses every feature.
#' @param alpha (Tunable) Numeric (0, 1\]: Significance level a parameter-instability test must reach before a node is split.
#' @param bonferroni Logical: If TRUE, Bonferroni-adjust the test p-values for the number of partitioning variables.
#' @param minsize (Tunable) Optional Integer [1, Inf): Fewest cases a node may hold. NULL uses ten times the number of parameters in a leaf's model.
#' @param maxdepth (Tunable) Optional Integer [1, Inf): Deepest the tree may grow. NULL is unlimited.
#' @param mtry (Tunable) Optional Integer [1, Inf): Partitioning variables sampled at each node. NULL tests every one.
#' @param trim (Tunable) Numeric [0, Inf): Trimming for the split-point search; a fraction of cases below 1, a count at or above it.
#' @param breakties Logical: If TRUE, break ties in numeric partitioning variables by adding noise.
#' @param prune (Tunable) Optional Character \{"AIC", "BIC"\}: Post-prune the grown tree by an information criterion. NULL keeps every split.
#' @param restart Logical: If TRUE, restart each leaf's model from scratch rather than from its parent's fit.
#' @param dfsplit Logical: If TRUE, count each split against the degrees of freedom when pruning.
#' @param numsplit (Tunable) Character \{"left", "center"\}: Where a numeric split is placed.
#' @param catsplit (Tunable) Character \{"binary", "multiway"\}: How a categorical variable is split.
#' @param ordinal (Tunable) Character \{"chisq", "max", "L2"\}: Test statistic for an ordered partitioning variable.
#' @param vcov Character \{"opg", "info", "sandwich"\}: Covariance estimator the instability test is built on.
#' @param nrep Integer [1, Inf): Simulation replicates for the p-value of an ordinal split statistic.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return GLMTreeHyperparameters object.
#'
#' @references
#' Zeileis A, Hothorn T, Hornik K (2008). Model-Based Recursive Partitioning.
#' \emph{Journal of Computational and Graphical Statistics}, 17(2), 492-514.
#' \doi{10.1198/106186008X319331}
#'
#' @author EDG
#' @export
#' @examples
#' glmtree_hyperparams <- setup_GLMTree(alpha = 0.01)
#' glmtree_hyperparams
setup_GLMTree <- function(
  # tunable
  alpha = 0.05,
  minsize = NULL,
  maxdepth = NULL,
  mtry = NULL,
  trim = 0.1,
  prune = NULL,
  numsplit = "left",
  catsplit = "binary",
  ordinal = "chisq",
  ifw = FALSE,
  # fixed
  regressors = NULL,
  partitioning_variables = NULL,
  bonferroni = TRUE,
  breakties = FALSE,
  restart = TRUE,
  dfsplit = TRUE,
  vcov = "opg",
  nrep = 10000L
) {
  apply_setup_defaults(GLMTreeHyperparameters)
  minsize <- clean_int(minsize)
  maxdepth <- clean_int(maxdepth)
  mtry <- clean_int(mtry)
  nrep <- clean_int(nrep)
  GLMTreeHyperparameters(
    regressors = regressors,
    partitioning_variables = partitioning_variables,
    alpha = alpha,
    bonferroni = bonferroni,
    minsize = minsize,
    maxdepth = maxdepth,
    mtry = mtry,
    trim = trim,
    breakties = breakties,
    prune = prune,
    restart = restart,
    dfsplit = dfsplit,
    numsplit = numsplit,
    catsplit = catsplit,
    ordinal = ordinal,
    vcov = vcov,
    nrep = nrep,
    ifw = ifw
  )
} # /rtemis::setup_GLMTree


# %% LINAD_LEAF_MODELS ----
# The leaf model is one flat choice of procedure and regularization, because
# an `applies_when` gate may not name a property that is itself gated. "constant" fits an intercept only, which is
# what reduces LINAD to the Additive Tree.
LINAD_LEAF_MODELS <- c("forward", "ridge", "elasticnet", "constant")


# %% linad_tree_props ----
#' Tree-level hyperparameters of a linear additive tree
#'
#' @description
#' The hyperparameters that describe **one** LINAD tree, shared by
#' `LINADHyperparameters` and `LINADForestHyperparameters`, declared once.
#' Arguments cover the defaults that differ between the two: a forest's trees
#' are strong learners, since averaging controls variance, which a single tree
#' controls through `learning_rate`.
#'
#' @param learning_rate Numeric: Default for `learning_rate`.
#' @param max_leaves Integer: Default for `max_leaves`.
#'
#' @return Named list of S7 properties.
#'
#' @author EDG
#' @keywords internal
#' @noRd
linad_tree_props <- function(learning_rate = 0.1, max_leaves = 20L) {
  list(
    # Growth ----
    max_leaves = prop_integer(
      max_leaves,
      min = 1L,
      tunable = TRUE,
      description = "Largest number of terminal nodes to grow. Plays the role the number of trees plays in gradient boosting."
    ),
    patience = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      tunable = TRUE,
      description = "Expansions without validation improvement before growth stops, as gradient boosting stops on rounds. Needs a validation set. Stopping bounds growth; the selected size minimizes validation loss over the curve reached. Unset disables patience-based early stopping."
    ),
    force_max_leaves = prop_boolean(
      FALSE,
      description = "Keep every leaf grown instead of selecting a tree size on the validation set."
    ),
    smooth_validation_curve = prop_boolean(
      NULL,
      nullable = TRUE,
      applies_when = list(force_max_leaves = FALSE),
      description = "Smooth the validation curve before reading its minimum. Steadier when the validation set is small. Unset does not smooth."
    ),
    min_cases_split = prop_integer(
      2L,
      min = 2L,
      tunable = TRUE,
      description = "Fewest cases a node may hold and still be considered for splitting."
    ),
    min_cases_leaf = prop_integer(
      1L,
      min = 1L,
      tunable = TRUE,
      description = "Fewest cases a split must leave on each side."
    ),
    min_cases_node_model = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      tunable = TRUE,
      applies_when = list(
        node_model = c("forward", "ridge", "elasticnet")
      ),
      description = "Fewest cases needed to fit a linear model at a node. Below it the node inherits its parent unchanged. Unset uses 10."
    ),
    # Leaf model ----
    node_model = prop_string(
      "forward",
      enum = LINAD_LEAF_MODELS,
      description = "Model fitted at each node. constant is the intercept-only model every decision tree node carries; the others add a linear model on top of it, regularized by lambda."
    ),
    nvmax = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      tunable = TRUE,
      applies_when = list(node_model = "forward"),
      description = "Most terms forward selection may add beside the intercept. An upper limit: the search stops earlier when a term fails the forward_stop criterion. Capped at the width of the design. Unset uses 3."
    ),
    forward_stop = prop_string(
      NULL,
      enum = c("bic", "aic", "none"),
      nullable = TRUE,
      tunable = TRUE,
      applies_when = list(node_model = "forward"),
      description = "Criterion a term must improve to be added: the Bayesian or Akaike criterion, or none to add nvmax terms. Shrinkage alone does not stop the search, since every added term reduces the residual sum of squares. Unset uses bic."
    ),
    lambda = prop_float(
      NULL,
      min = 0,
      nullable = TRUE,
      tunable = TRUE,
      applies_when = list(
        node_model = c("forward", "ridge", "elasticnet")
      ),
      description = "L2 penalty on the node models, on a standardized design so one value means the same at every node. Under forward selection it penalizes the fit and the search alike. Unset uses 0.05."
    ),
    alpha = prop_float(
      NULL,
      min = 0,
      max = 1,
      nullable = TRUE,
      tunable = TRUE,
      applies_when = list(node_model = "elasticnet"),
      description = "Elastic-net mixing: 0 is ridge, 1 is lasso. Unset uses 1."
    ),
    learning_rate = prop_float(
      learning_rate,
      exclusive_min = 0,
      max = 1,
      tunable = TRUE,
      description = "Shrinkage applied to every functional update."
    ),
    # Root model ----
    root_model = prop_string(
      NULL,
      enum = LINAD_LEAF_MODELS,
      nullable = TRUE,
      description = "Model fitted at the root. Unset uses node_model."
    ),
    root_nvmax = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      tunable = TRUE,
      description = "nvmax for the root model. Unset uses nvmax. Ignored unless the root model is forward selection."
    ),
    root_lambda = prop_float(
      NULL,
      min = 0,
      nullable = TRUE,
      tunable = TRUE,
      description = "lambda for the root model. Unset uses lambda. Ignored unless the root model is penalized."
    ),
    root_alpha = prop_float(
      NULL,
      min = 0,
      max = 1,
      nullable = TRUE,
      tunable = TRUE,
      description = "alpha for the root model. Unset uses alpha. Ignored unless the root model is an elastic net."
    ),
    root_forward_stop = prop_string(
      NULL,
      enum = c("bic", "aic", "none"),
      nullable = TRUE,
      tunable = TRUE,
      description = "forward_stop for the root model. Unset uses forward_stop, or bic where forward_stop is unset. Ignored unless the root model is forward selection."
    ),
    root_node_test = prop_string(
      NULL,
      enum = c("none", "aic", "bic"),
      nullable = TRUE,
      tunable = TRUE,
      description = "node_test for the root model. Unset uses node_test, or none where node_test is unset. Ignored unless the root model is ridge or elasticnet."
    ),
    root_learning_rate = prop_float(
      1,
      min = 0,
      max = 1,
      tunable = TRUE,
      description = "Shrinkage applied to the root model's slopes. 0 fits no root model, so the first step is a split; 1 fits it in full."
    ),
    # Splitting ----
    node_test = prop_string(
      NULL,
      enum = c("none", "aic", "bic"),
      nullable = TRUE,
      tunable = TRUE,
      applies_when = list(node_model = c("ridge", "elasticnet")),
      description = "Information criterion a node's slopes must improve over the constant alone; a node whose slopes do not improve it carries the constant only. aic charges 2 per nonzero slope and bic log(n). Applies to the shrinking node models; forward selection applies the same criterion per term through forward_stop. Unset uses none."
    ),
    split_criterion = prop_string(
      NULL,
      enum = c("mean", "linear"),
      nullable = TRUE,
      tunable = TRUE,
      applies_when = list(split_search = "stump"),
      description = "What the stump search scores a candidate side by: the level its fit explains, or its level and its slope in the split variable. linear detects a change of slope in the split variable, such as a parabola's vertex, which the level criterion does not; where the change belongs to another variable, it can select a split on the wrong one. Unset uses mean."
    ),
    split_search = prop_string(
      "stump",
      enum = c("stump", "exhaustive"),
      description = "How a split is chosen. stump takes the best squared-error split of the gradient; exhaustive scores each candidate by the loss after fitting both child models."
    ),
    split_binning = prop_integer(
      NULL,
      min = 2L,
      nullable = TRUE,
      tunable = TRUE,
      description = "Discretize each numeric feature into this many equal-frequency bins and consider only bin boundaries as splits. Applies to both split searches. Unset considers every distinct value."
    ),
    split_bin_type = prop_string(
      "frequency",
      enum = c("frequency", "width"),
      tunable = TRUE,
      description = "How split_binning places bin edges: frequency spaces them evenly through the cases, width evenly through the feature's range."
    ),
    n_cuts = prop_integer(
      NULL,
      min = 2L,
      nullable = TRUE,
      tunable = TRUE,
      applies_when = list(split_search = "exhaustive"),
      description = "Number of cut points tried per feature by the exhaustive search. split_bin_type decides how they are spaced. Unset uses 20."
    ),
    # Feature roles ----
    # Two independent axes: whether a feature may define a partition, and
    # whether its modeled effect is absent, shared by every subgroup, or free
    # to change along a path. NULL means no constraint imposed on each, which
    # reads as all, all, and nothing pinned.
    split_features = prop_string(
      NULL,
      nullable = TRUE,
      vector = TRUE,
      data_bound = "feature_names",
      description = "Features that may define a split. Unset imposes no constraint, so every feature may. Independent of the linear roles: a feature can split without entering any node model, or the reverse."
    ),
    linear_features = prop_string(
      NULL,
      nullable = TRUE,
      vector = TRUE,
      data_bound = "feature_names",
      description = "Features that get a slope in the node models. Unset imposes no constraint, so every feature does. A tree with no slopes at all is node_model = constant."
    ),
    global_features = prop_string(
      NULL,
      nullable = TRUE,
      vector = TRUE,
      data_bound = "feature_names",
      description = "Linear features whose slope is shared by every leaf: the root estimates it and no node below may change it. Must be a subset of linear_features where that is set. Unset imposes no constraint, so no coefficient is pinned and every linear feature may adapt."
    ),
    # Soft weighting ----
    gamma = prop_float(
      0.1,
      min = 0,
      max = 1,
      tunable = TRUE,
      description = "Weight retained by a case in the branch it does not belong to. 0 is a hard partition; larger values share influence and reduce variance."
    ),
    # Step size and node selection ----
    line_search = prop_string(
      "expansion",
      enum = c("expansion", "child", "none"),
      tunable = TRUE,
      description = "Scope of the Newton step for each update: one per expansion, one per child, or none."
    ),
    line_search_max = prop_float(
      1000,
      exclusive_min = 0,
      description = "Largest absolute step the line search may take."
    ),
    constant_rule = prop_string(
      "closed_form",
      enum = c("closed_form", "least_squares"),
      tunable = TRUE,
      description = "Rule for a node's constant: the manuscript's closed forms, or the weighted mean of the residual. Identical for regression; they differ only for classification."
    ),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    )
  )
} # /rtemis::linad_tree_props


# %% LINADHyperparameters ----
#' @title LINADHyperparameters
#'
#' @description
#' Hyperparameters subclass for LINAD, the Linear Additive Tree.
#'
#' @author EDG
#' @keywords internal
#' @noRd
LINADHyperparameters <- schema_class(
  name = "LINADHyperparameters",
  parent = Hyperparameters,
  properties = c(
    list(
      algorithm = prop_algorithm("LINAD"),
      # Run state: the leaf count validation selected, written by the Tuner.
      # A grid cell selects its size on the inner resample's held-out fold and
      # the final fit gets no validation set, so without carrying this the model
      # that ships keeps every leaf it grew -- larger than the one measured.
      # LINADForest needs no counterpart: every tree has out-of-bag cases.
      best_n_leaves = prop_state(prop_integer(
        NULL,
        min = 1L,
        nullable = TRUE,
        description = "Leaf count selected on validation data during tuning."
      ))
    ),
    linad_tree_props()
  ),
  validator = function(self) check_applies_when(self),
  rules = list(SubsetOf(
    id = "linad.global-features",
    subset = "global_features",
    superset = "linear_features",
    message = "global_features must be a subset of linear_features when both are set."
  )),
  reporting = list(
    primary = c(
      "max_leaves",
      "node_model",
      "learning_rate",
      "gamma",
      "lambda",
      "nvmax",
      "min_cases_leaf"
    )
  ),
  publication = SchemaPublication(
    role = "leaf",
    description = "Linear Additive Tree.",
    order = 22L
  )
) # /rtemis::LINADHyperparameters


# %% setup_LINAD ----
#' Setup LINAD Hyperparameters
#'
#' Setup hyperparameters for LINAD, the Linear Additive Tree. LINAD
#' generalizes the decision tree and the regularized linear model: CART, the
#' Additive Tree, and a penalized linear fit are each a special case of it,
#' recovered exactly by the hyperparameter combinations given under Details.
#'
#' @details
#' Every node carries a constant, as any decision tree's nodes do. `node_model`
#' selects the model fitted at each node: `"constant"` for that constant alone,
#' or a regularized linear model on top of it. With `max_leaves` and `gamma`,
#' these settings span a hyperparameter space that contains the following
#' algorithms and the models between them.
#'
#' @section What LINAD generalizes:
#' Each of the following is a special case of LINAD, recovered exactly:
#'
#' \describe{
#'   \item{A pure linear model}{`max_leaves = 1`. Nothing is split, so the model
#'     is the root's alone -- ridge, elastic net or forward stepwise selection,
#'     whichever `node_model` names. Verified against a direct penalized solve.}
#'   \item{CART}{`node_model = "constant"`, `gamma = 0`, `learning_rate = 1`,
#'     `line_search = "none"`. Constants only, a hard partition and no
#'     shrinkage. Fitted values match `rpart`'s to machine precision.}
#'   \item{The Additive Tree}{The same, with `gamma > 0`. Soft weighting is
#'     precisely what separates the Additive Tree from CART (Luna and
#'     colleagues, 2019; see References).}
#'   \item{LINAD}{Any `node_model` other than `"constant"`, with
#'     `max_leaves > 1` -- a tree whose nodes each carry a linear model.}
#' }
#'
#' Every setting named above is tunable, so the data can select where a dataset
#' belongs in that space:
#' a linear generating process should select a full root fit and no splitting,
#' while terminal nodes needing opposite-signed coefficients should select a
#' split first. `root_learning_rate` is the dial for that first step -- at 0 the
#' root is the outcome's mean and the tree splits first, at 1 a full linear
#' model is fitted before any split.
#'
#' @section How it grows:
#' LINAD fits a regularized linear model on the whole sample, splits on the
#' gradient of the loss, fits a model on each side of the split, and repeats.
#' Every update is linear, so the coefficients along a root-to-leaf path sum:
#' the finished model is a tree with one linear model per leaf, optimized
#' stagewise rather than fitted leaf by leaf. Prediction routes a case to its
#' leaf and evaluates that leaf's coefficients.
#'
#' Splits are found on the features as given, so a factor splits on a set of its
#' levels; the node models use a reference-coded design matrix built internally.
#' LINAD therefore needs no encoding preprocessor and handles factors directly.
#'
#' `max_leaves` plays the role that the number of trees plays in gradient
#' boosting, and like it is chosen on held-out data: the tree is grown to
#' `max_leaves` and the size with the lowest validation loss is kept, unless
#' `force_max_leaves` is TRUE. Pass `dat_validation` to [train] to control the
#' set that choice is made on.
#'
#' `gamma` lets every case carry weight into both branches, decaying as
#' `gamma^depth`, so each node's model is pulled toward the fit to the rest of
#' the data, which reduces variance.
#'
#' `split_search = "exhaustive"` scores each candidate split by the loss after
#' fitting both child models, rather than taking the best split of the gradient.
#' It costs more per split and detects an interaction that changes another
#' feature's slope without changing either side's mean, which leaves no trace
#' in any one feature's marginal fit.
#'
#' A node's model is fitted to what its parent left, so its slopes are the
#' *change* to the parent's coefficients and `lambda` and `alpha` penalize that
#' change. At `alpha = 1` the change is a lasso, so a feature whose coefficient
#' does not need to move gets exactly zero and inherits its parent's value, so
#' each feature's effect adapts or stays fixed per node. Ridge
#' shrinks every change but zeroes none, so every coefficient moves at every
#' node.
#'
#' `node_test` selects, node by node, between a linear model and a constant:
#' the slopes are kept only where they improve the node's information
#' criterion, and the node carries a constant otherwise. The resulting tree
#' carries coefficients only in regions where the response is locally linear.
#' The test can reduce accuracy; the default is `"none"`.
#'
#' It applies to the shrinking models only. Forward selection applies the same
#' criterion per term through `forward_stop`, and a set of terms that each
#' passes it also passes it jointly.
#'
#' `split_criterion` sets what the stump scores a side by. `"mean"` scores the
#' level its fit explains, the CART criterion, which does not detect curvature:
#' a parabola's two halves have the same mean, so the split at the vertex
#' scores near last. `"linear"` adds the slope in the split variable, at one
#' further pass per feature per node, and on such a problem recovers the
#' exhaustive search's fit. It does not detect the cross-variable case above,
#' and where the change belongs to another feature it can select a split on
#' the wrong one. The default is `"mean"`.
#'
#' `split_binning` discretizes numeric features before either search, so a
#' candidate split falls on a bin boundary rather than between any two distinct
#' values; `n_cuts` then thins what is left, for the exhaustive search only.
#' `split_bin_type` governs both: `"frequency"` spaces cuts evenly through the
#' cases, `"width"` evenly through the feature's range.
#'
#' @section Feature roles:
#' A feature's behavior has two independent axes: whether it may **define a
#' partition**, and whether its modeled **effect** is absent, shared by every
#' subgroup, or free to change along a path. Three name-based selectors set
#' them, and on each of the three NULL imposes no constraint, which means "all"
#' for the first two and "nothing pinned" for the third:
#'
#' \describe{
#'   \item{`split_features`}{Features the tree may split on.}
#'   \item{`linear_features`}{Features that receive a slope in the node models.}
#'   \item{`global_features`}{Linear features whose slope is shared by every
#'     leaf: the root estimates it and no node below may change it. Must be a
#'     subset of `linear_features` where that is set.}
#' }
#'
#' The axes are independent, so a feature may split without entering any node
#' model, enter every node model without ever splitting, do both, or neither.
#' Roles are assigned to **source features**: naming a factor moves all of its
#' encoded columns together, never one of them.
#'
#' Declaring effect scope turns LINAD into a varying-coefficient model with a
#' hierarchical form: a global baseline plus the node deviations accumulated
#' down the path. `global` is a hard constraint on the coefficient and holds
#' exactly at any `gamma`. `gamma` is a soft constraint, pulling every node's
#' fit toward the fit to the rest of the data until, at `gamma = 1`, every
#' coefficient is effectively global. The two are independent: `gamma` sets how
#' far a node's adaptive coefficients may move, and `global_features` sets
#' which coefficients may move.
#'
#' Because a global coefficient is estimated at the root, `root_learning_rate`
#' shrinks it: at 0 the root fits no slopes and a global feature carries no
#' effect anywhere.
#'
#' The constrained family has these reductions. No splits (`max_leaves = 1`)
#' is a penalized linear model; `node_model = "constant"` is a tree of
#' constants; making every linear feature global gives a tree with shared
#' coefficients and node-specific constants; and leaving all three NULL
#' reproduces unconstrained LINAD exactly.
#'
#' The split search cost is linear in the number of candidate features, so
#' restricting the split set reduces training time on wide data.
#'
#' @section Learning rate and the root model:
#' `learning_rate` shrinks the update made at each node. It does not shrink
#' the root, which `root_learning_rate` governs and which defaults to 1: the
#' root model is the initialization `F_0`, not a boosting step.
#'
#' Consequently, for any `learning_rate`, the fit includes the full global
#' linear model at the root. On data whose signal is largely linear, shrinking
#' the tree's correction changes the metrics little, and different small
#' learning rates give similar fits. On a signal the root cannot represent,
#' such as a step with no linear component, the same sweep moves test
#' R-squared from 0.58 to 0.97.
#'
#' To shrink everything, including the root, set `root_learning_rate` to the
#' same value. A small rate then under-fits: at `1e-6` the fit reduces to the
#' constant that minimizes the loss (the weighted mean of the outcome, or half
#' its log odds for a classification), which scores an R-squared of 0. `root_learning_rate` interpolates between that constant and
#' the full linear model, never towards zero.
#'
#' The `line_search` step does not counteract this. It is scale-free (for
#' squared error it is the exact minimizer along the update direction, near 1
#' for any residual size), so the applied step stays proportional to
#' `learning_rate`. Measured node updates scale linearly with it, by a factor
#' of 50 across a 50-fold change in the rate.
#'
#' `line_search` and `constant_rule` each select among
#' alternative update rules -- the scope of the Newton step, which frontier node
#' is split next, and how a node's constant is computed. Each is tunable.
#'
#' @param max_leaves (Tunable) Integer [1, Inf): Largest number of terminal nodes to grow.
#' @param patience (Tunable) Optional Integer [1, Inf): Expansions without validation improvement before growth stops. Requires a validation set. NULL disables patience-based early stopping.
#' @param force_max_leaves Logical: If TRUE, keep every leaf grown instead of selecting a size on the validation set.
#' @param smooth_validation_curve Optional Logical: If TRUE, smooth the validation curve before reading its minimum. Applies only when `force_max_leaves` is FALSE. NULL does not smooth.
#' @param min_cases_split (Tunable) Integer [2, Inf): Fewest cases a node may hold and still be considered for splitting.
#' @param min_cases_leaf (Tunable) Integer [1, Inf): Fewest cases a split must leave on each side.
#' @param min_cases_node_model (Tunable) Optional Integer [1, Inf): Fewest cases needed to fit a linear model at a node. Applies only when `node_model` is not "constant". NULL uses 10.
#' @param node_model Character \{"forward", "ridge", "elasticnet", "constant"\}: Model fitted at each node. "constant" is the intercept-only model every decision tree node carries; the others add a regularized linear model on top of it.
#' @param nvmax (Tunable) Optional Integer [1, Inf): Most terms forward selection may add beside the intercept. Applies only when `node_model` is "forward". NULL uses 3.
#' @param forward_stop (Tunable) Optional Character \{"bic", "aic", "none"\}: Criterion a term must improve to be added by forward selection. Applies only when `node_model` is "forward". NULL uses "bic".
#' @param lambda (Tunable) Optional Numeric [0, Inf): L2 penalty on the leaf models. Applies only when `node_model` is "forward", "ridge" or "elasticnet". NULL uses 0.05.
#' @param alpha (Tunable) Optional Numeric \[0, 1\]: Elastic-net mixing, 0 ridge to 1 lasso. Applies only when `node_model` is "elasticnet". NULL uses 1.
#' @param learning_rate (Tunable) Numeric (0, 1\]: Shrinkage applied to every functional update.
#' @param root_model Optional Character \{"forward", "ridge", "elasticnet", "constant"\}: Model fitted at the root. NULL uses `node_model`.
#' @param root_nvmax (Tunable) Optional Integer [1, Inf): `nvmax` for the root model. NULL uses `nvmax`.
#' @param root_lambda (Tunable) Optional Numeric [0, Inf): `lambda` for the root model. NULL uses `lambda`.
#' @param root_alpha (Tunable) Optional Numeric \[0, 1\]: `alpha` for the root model. NULL uses `alpha`.
#' @param root_forward_stop (Tunable) Optional Character \{"bic", "aic", "none"\}: `forward_stop` for the root model. NULL uses `forward_stop`, or "bic" where that is NULL. Applies only when the root model is "forward".
#' @param root_node_test (Tunable) Optional Character \{"none", "aic", "bic"\}: `node_test` for the root model. NULL uses `node_test`, or "none" where that is NULL. Applies only when the root model is "ridge" or "elasticnet".
#' @param root_learning_rate (Tunable) Numeric \[0, 1\]: Shrinkage applied to the root model's slopes.
#' @param split_search Character \{"stump", "exhaustive"\}: How a split is chosen.
#' @param split_binning (Tunable) Optional Integer [2, Inf): Discretize each numeric feature into this many bins and consider only bin boundaries as splits. Applies to both split searches.
#' @param split_bin_type (Tunable) Character \{"frequency", "width"\}: How bin edges are placed.
#' @param node_test (Tunable) Optional Character \{"none", "aic", "bic"\}: Information criterion a node's slopes must improve over the constant alone. Applies only when `node_model` is "ridge" or "elasticnet"; forward selection uses `forward_stop`. NULL uses "none".
#' @param split_criterion (Tunable) Optional Character \{"mean", "linear"\}: What the stump search scores a candidate side by. Applies only when `split_search` is "stump". NULL uses "mean".
#' @param n_cuts (Tunable) Optional Integer [2, Inf): Cut points tried per feature; `split_bin_type` decides their spacing. Applies only when `split_search` is "exhaustive". NULL uses 20.
#' @param split_features Optional Character vector: Features that may define a split. NULL imposes no constraint, so every feature may.
#' @param linear_features Optional Character vector: Features that get a slope in the node models. NULL imposes no constraint, so every feature does.
#' @param global_features Optional Character vector: Linear features whose slope is shared by every leaf. Must be a subset of `linear_features` where that is set. NULL imposes no constraint, so no coefficient is pinned.
#' @param gamma (Tunable) Numeric \[0, 1\]: Weight a case retains in the branch it does not belong to. 0 is a hard partition.
#' @param line_search (Tunable) Character \{"expansion", "child", "none"\}: Scope of the Newton step for each update.
#' @param line_search_max Numeric (0, Inf): Largest absolute step the line search may take.
#' @param constant_rule (Tunable) Character \{"closed_form", "least_squares"\}: How a node's constant is computed. The two coincide for regression and differ only for classification.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return LINADHyperparameters object.
#'
#' @references
#' Luna JM, Gennatas ED, Ungar LH, Eaton E, Diffenderfer ES, Jensen ST,
#' Simone CB 2nd, Friedman JH, Solberg TD, Valdes G (2019).
#' Building more accurate decision trees with the additive tree.
#' \emph{Proceedings of the National Academy of Sciences}, 116(40), 19887-19893.
#' \doi{10.1073/pnas.1816748116}
#'
#' @author EDG
#' @export
#' @examples
#' linad_hyperparams <- setup_LINAD(max_leaves = 10L, learning_rate = 0.1)
#' linad_hyperparams
#' # The Additive Tree is LINAD without the linear models
#' addtree_hyperparams <- setup_LINAD(node_model = "constant", gamma = 0.8)
#' addtree_hyperparams
setup_LINAD <- function(
  # tunable
  max_leaves = 20L,
  min_cases_split = 2L,
  min_cases_leaf = 1L,
  min_cases_node_model = NULL,
  nvmax = NULL,
  forward_stop = NULL,
  lambda = NULL,
  alpha = NULL,
  learning_rate = 0.1,
  root_nvmax = NULL,
  root_lambda = NULL,
  root_alpha = NULL,
  root_learning_rate = 1,
  n_cuts = NULL,
  gamma = 0.1,
  split_binning = NULL,
  split_bin_type = "frequency",
  node_test = NULL,
  split_criterion = NULL,
  line_search = "expansion",
  constant_rule = "closed_form",
  ifw = FALSE,
  # fixed
  patience = NULL,
  force_max_leaves = FALSE,
  smooth_validation_curve = NULL,
  node_model = "forward",
  root_model = NULL,
  split_search = "stump",
  split_features = NULL,
  linear_features = NULL,
  global_features = NULL,
  line_search_max = 1000,
  # Last: positional calls bind every argument above at a fixed position.
  root_forward_stop = NULL,
  root_node_test = NULL
) {
  apply_setup_defaults(LINADHyperparameters)
  max_leaves <- clean_int(max_leaves)
  min_cases_split <- clean_int(min_cases_split)
  min_cases_leaf <- clean_int(min_cases_leaf)
  min_cases_node_model <- clean_int(min_cases_node_model)
  nvmax <- clean_int(nvmax)
  root_nvmax <- clean_int(root_nvmax)
  n_cuts <- clean_int(n_cuts)
  split_binning <- clean_int(split_binning)
  LINADHyperparameters(
    max_leaves = max_leaves,
    patience = patience,
    force_max_leaves = force_max_leaves,
    smooth_validation_curve = smooth_validation_curve,
    min_cases_split = min_cases_split,
    min_cases_leaf = min_cases_leaf,
    min_cases_node_model = min_cases_node_model,
    node_model = node_model,
    nvmax = nvmax,
    forward_stop = forward_stop,
    lambda = lambda,
    alpha = alpha,
    learning_rate = learning_rate,
    root_model = root_model,
    root_nvmax = root_nvmax,
    root_lambda = root_lambda,
    root_alpha = root_alpha,
    root_forward_stop = root_forward_stop,
    root_node_test = root_node_test,
    root_learning_rate = root_learning_rate,
    split_search = split_search,
    split_binning = split_binning,
    split_bin_type = split_bin_type,
    node_test = node_test,
    split_criterion = split_criterion,
    n_cuts = n_cuts,
    split_features = split_features,
    linear_features = linear_features,
    global_features = global_features,
    gamma = gamma,
    line_search = line_search,
    line_search_max = line_search_max,
    constant_rule = constant_rule,
    ifw = ifw
  )
} # /rtemis::setup_LINAD


# %% LINADForestHyperparameters ----
#' @title LINADForestHyperparameters
#'
#' @description
#' Hyperparameters subclass for LINADForest, a bagged ensemble of linear
#' additive trees. Every tree-level hyperparameter is LINAD's own, declared once
#' in `linad_tree_props()`; `n_trees`, `mtry_split` and `mtry_tree` are what the
#' ensemble adds.
#'
#' @author EDG
#' @keywords internal
#' @noRd
LINADForestHyperparameters <- schema_class(
  name = "LINADForestHyperparameters",
  parent = Hyperparameters,
  properties = c(
    list(
      algorithm = prop_algorithm("LINADForest"),
      # Ensemble ----
      n_trees = prop_integer(
        50L,
        min = 1L,
        tunable = TRUE,
        description = "Number of trees in the forest."
      ),
      mtry_split = prop_integer(
        NULL,
        min = 1L,
        nullable = TRUE,
        tunable = TRUE,
        data_bound = "n_features",
        description = "Features sampled at each split search. Unset scans every feature the tree holds."
      ),
      mtry_tree = prop_integer(
        NULL,
        min = 1L,
        nullable = TRUE,
        tunable = TRUE,
        data_bound = "n_features",
        description = "Features available to a whole tree, splits and node models alike. Unset gives every tree every feature."
      )
    ),
    # A forest's trees are strong learners: averaging controls variance, which
    # a single tree controls through its learning rate.
    linad_tree_props(learning_rate = 1, max_leaves = 20L)
  ),
  validator = function(self) check_applies_when(self),
  rules = list(SubsetOf(
    id = "linad.global-features",
    subset = "global_features",
    superset = "linear_features",
    message = "global_features must be a subset of linear_features when both are set."
  )),
  reporting = list(
    primary = c(
      "n_trees",
      "mtry_tree",
      "mtry_split",
      "max_leaves",
      "node_model",
      "learning_rate",
      "gamma",
      "lambda",
      "nvmax",
      "min_cases_leaf"
    )
  ),
  publication = SchemaPublication(
    role = "leaf",
    description = "Bagged ensemble of Linear Additive Trees.",
    order = 23L
  )
) # /rtemis::LINADForestHyperparameters


# %% setup_LINADForest ----
#' Setup LINADForest Hyperparameters
#'
#' Setup hyperparameters for LINADForest: a bagged ensemble of Linear Additive
#' Trees. Each tree is fitted on a bootstrap sample of the cases, restricted to
#' `mtry_tree` of the features, searching `mtry_split` of them at each split,
#' and chooses its own number of leaves on the cases its bootstrap left out.
#'
#' @details
#' Every tree-level hyperparameter of [setup_LINAD] is available here and
#' tunable. The size of each tree is selected per tree from its out-of-bag
#' cases, so the defaults are usable without tuning.
#'
#' @section How the trees differ:
#' Three sources of variation, each acting at a different level:
#'
#' \describe{
#'   \item{The bootstrap}{Each tree is fitted on `n` cases drawn with
#'     replacement, so roughly 37% of cases are out-of-bag for any given tree.}
#'   \item{`mtry_tree`}{Each tree is restricted to a random subset of the
#'     features, for its splits and its node models alike. A tree's coefficients
#'     then cover only the features it held.}
#'   \item{`mtry_split`}{Each split search sees a fresh sample of the features
#'     the tree holds, which decorrelates the trees further. If that sample
#'     finds no split that reduces the loss, the node is searched again over
#'     every feature, so `mtry_split` changes which split is made and never
#'     whether a node can split.}
#' }
#'
#' Both `mtry_*` default to NULL, meaning every feature.
#'
#' @section Choosing each tree's size:
#' A LINAD tree picks its number of leaves on held-out data, as gradient
#' boosting picks its number of trees. Each tree selects its size on its own
#' out-of-bag cases, so no validation set is required. `force_max_leaves =
#' TRUE` turns the selection off and grows every tree to `max_leaves`.
#'
#' The same out-of-bag predictions give the fitted forest an error estimate with
#' no resampling, reported by `print()`.
#'
#' @section Defaults that differ from a single tree:
#' `learning_rate` defaults to 1, where a single tree uses 0.1. A single LINAD
#' tree shrinks each node update to control its variance; in a forest,
#' averaging controls variance, so each tree is a strong learner, as a random
#' forest's trees are unpruned.
#'
#' @section Workers:
#' LINADForest parallelizes across trees, by process rather than by thread.
#' `n_workers_algorithm` therefore has an effect only when the run is not
#' already dispatching: inside a parallel outer fold the forest runs its trees
#' sequentially, since a fold may not dispatch again. For a threaded backend
#' such as Ranger the same setting means threads within each fold.
#'
#' @param n_trees (Tunable) Integer [1, Inf): Number of trees in the forest.
#' @param mtry_split (Tunable) Optional Integer [1, Inf): Features sampled at each split search. NULL scans every feature the tree holds.
#' @param mtry_tree (Tunable) Optional Integer [1, Inf): Features available to a whole tree. NULL gives every tree every feature.
#' @param max_leaves (Tunable) Integer [1, Inf): Largest number of terminal nodes to grow in each tree.
#' @param patience (Tunable) Optional Integer [1, Inf): Expansions without validation improvement before growth stops. Requires a validation set. NULL disables patience-based early stopping.
#' @param force_max_leaves Logical: If TRUE, grow every tree to `max_leaves` instead of selecting a size on its out-of-bag cases.
#' @param smooth_validation_curve Optional Logical: If TRUE, smooth the out-of-bag curve before reading its minimum. Applies only when `force_max_leaves` is FALSE. NULL does not smooth.
#' @param min_cases_split (Tunable) Integer [2, Inf): Fewest cases a node may hold and still be considered for splitting.
#' @param min_cases_leaf (Tunable) Integer [1, Inf): Fewest cases a split must leave on each side.
#' @param min_cases_node_model (Tunable) Optional Integer [1, Inf): Fewest cases needed to fit a linear model at a node. Applies only when `node_model` fits one. NULL uses 10.
#' @param node_model Character \{"forward", "ridge", "elasticnet", "constant"\}: Model fitted at each node.
#' @param nvmax (Tunable) Optional Integer [1, Inf): Most terms forward selection may add beside the intercept. Applies only when `node_model` is "forward". NULL uses 3.
#' @param forward_stop (Tunable) Optional Character \{"bic", "aic", "none"\}: Criterion a term must improve to be added by forward selection. Applies only when `node_model` is "forward". NULL uses "bic".
#' @param lambda (Tunable) Optional Numeric [0, Inf): L2 penalty on the node models. Applies only when `node_model` is "forward", "ridge" or "elasticnet". NULL uses 0.05.
#' @param alpha (Tunable) Optional Numeric \[0, 1\]: Elastic-net mixing, 0 ridge to 1 lasso. Applies only when `node_model` is "elasticnet". NULL uses 1.
#' @param learning_rate (Tunable) Numeric (0, 1\]: Shrinkage applied to every functional update.
#' @param root_model Optional Character \{"forward", "ridge", "elasticnet", "constant"\}: Model fitted at each tree's root. NULL uses `node_model`.
#' @param root_nvmax (Tunable) Optional Integer [1, Inf): `nvmax` for the root model. NULL uses `nvmax`.
#' @param root_lambda (Tunable) Optional Numeric [0, Inf): `lambda` for the root model. NULL uses `lambda`.
#' @param root_alpha (Tunable) Optional Numeric \[0, 1\]: `alpha` for the root model. NULL uses `alpha`.
#' @param root_forward_stop (Tunable) Optional Character \{"bic", "aic", "none"\}: `forward_stop` for the root model. NULL uses `forward_stop`, or "bic" where that is NULL. Applies only when the root model is "forward".
#' @param root_node_test (Tunable) Optional Character \{"none", "aic", "bic"\}: `node_test` for the root model. NULL uses `node_test`, or "none" where that is NULL. Applies only when the root model is "ridge" or "elasticnet".
#' @param root_learning_rate (Tunable) Numeric \[0, 1\]: Shrinkage applied to the root model's slopes.
#' @param split_search Character \{"stump", "exhaustive"\}: How a split is chosen.
#' @param split_binning (Tunable) Optional Integer [2, Inf): Discretize each numeric feature into this many bins and consider only bin boundaries as splits.
#' @param split_bin_type (Tunable) Character \{"frequency", "width"\}: How bin edges are placed.
#' @param node_test (Tunable) Optional Character \{"none", "aic", "bic"\}: Information criterion a node's slopes must improve over the constant alone. Applies only when `node_model` is "ridge" or "elasticnet"; forward selection uses `forward_stop`. NULL uses "none".
#' @param split_criterion (Tunable) Optional Character \{"mean", "linear"\}: What the stump search scores a candidate side by. Applies only when `split_search` is "stump". NULL uses "mean".
#' @param n_cuts (Tunable) Optional Integer [2, Inf): Cut points tried per feature. Applies only when `split_search` is "exhaustive". NULL uses 20.
#' @param split_features Optional Character vector: Features that may define a split. NULL imposes no constraint, so every feature may. `mtry_split` samples within this set.
#' @param linear_features Optional Character vector: Features that get a slope in the node models. NULL imposes no constraint, so every feature does.
#' @param global_features Optional Character vector: Linear features whose slope is shared by every leaf of a tree. Must be a subset of `linear_features` where that is set. NULL imposes no constraint.
#' @param gamma (Tunable) Numeric \[0, 1\]: Weight a case retains in the branch it does not belong to. 0 is a hard partition.
#' @param line_search (Tunable) Character \{"expansion", "child", "none"\}: Scope of the Newton step for each update.
#' @param line_search_max Numeric (0, Inf): Largest absolute step the line search may take.
#' @param constant_rule (Tunable) Character \{"closed_form", "least_squares"\}: How a node's constant is computed.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return LINADForestHyperparameters object.
#'
#' @references
#' Wager S, Hastie T, Efron B (2014).
#' Confidence intervals for random forests: the jackknife and the infinitesimal
#' jackknife. \emph{Journal of Machine Learning Research}, 15, 1625-1651.
#'
#' @author EDG
#' @export
#' @examples
#' linadforest_hyperparams <- setup_LINADForest(n_trees = 25L)
#' linadforest_hyperparams
setup_LINADForest <- function(
  # tunable
  n_trees = 50L,
  mtry_split = NULL,
  mtry_tree = NULL,
  max_leaves = 20L,
  min_cases_split = 2L,
  min_cases_leaf = 1L,
  min_cases_node_model = NULL,
  nvmax = NULL,
  forward_stop = NULL,
  lambda = NULL,
  alpha = NULL,
  learning_rate = 1,
  root_nvmax = NULL,
  root_lambda = NULL,
  root_alpha = NULL,
  root_learning_rate = 1,
  n_cuts = NULL,
  gamma = 0.1,
  split_binning = NULL,
  split_bin_type = "frequency",
  node_test = NULL,
  split_criterion = NULL,
  line_search = "expansion",
  constant_rule = "closed_form",
  ifw = FALSE,
  # fixed
  patience = NULL,
  force_max_leaves = FALSE,
  smooth_validation_curve = NULL,
  node_model = "forward",
  root_model = NULL,
  split_search = "stump",
  split_features = NULL,
  linear_features = NULL,
  global_features = NULL,
  line_search_max = 1000,
  # Last: positional calls bind every argument above at a fixed position.
  root_forward_stop = NULL,
  root_node_test = NULL
) {
  apply_setup_defaults(LINADForestHyperparameters)
  n_trees <- clean_int(n_trees)
  mtry_split <- clean_int(mtry_split)
  mtry_tree <- clean_int(mtry_tree)
  max_leaves <- clean_int(max_leaves)
  min_cases_split <- clean_int(min_cases_split)
  min_cases_leaf <- clean_int(min_cases_leaf)
  min_cases_node_model <- clean_int(min_cases_node_model)
  nvmax <- clean_int(nvmax)
  root_nvmax <- clean_int(root_nvmax)
  n_cuts <- clean_int(n_cuts)
  split_binning <- clean_int(split_binning)
  LINADForestHyperparameters(
    n_trees = n_trees,
    mtry_split = mtry_split,
    mtry_tree = mtry_tree,
    max_leaves = max_leaves,
    patience = patience,
    force_max_leaves = force_max_leaves,
    smooth_validation_curve = smooth_validation_curve,
    min_cases_split = min_cases_split,
    min_cases_leaf = min_cases_leaf,
    min_cases_node_model = min_cases_node_model,
    node_model = node_model,
    nvmax = nvmax,
    forward_stop = forward_stop,
    lambda = lambda,
    alpha = alpha,
    learning_rate = learning_rate,
    root_model = root_model,
    root_nvmax = root_nvmax,
    root_lambda = root_lambda,
    root_alpha = root_alpha,
    root_forward_stop = root_forward_stop,
    root_node_test = root_node_test,
    root_learning_rate = root_learning_rate,
    split_search = split_search,
    split_binning = split_binning,
    split_bin_type = split_bin_type,
    node_test = node_test,
    split_criterion = split_criterion,
    n_cuts = n_cuts,
    split_features = split_features,
    linear_features = linear_features,
    global_features = global_features,
    gamma = gamma,
    line_search = line_search,
    line_search_max = line_search_max,
    constant_rule = constant_rule,
    ifw = ifw
  )
} # /rtemis::setup_LINADForest


# %% GLMNETHyperparameters ----
#' @title GLMNETHyperparameters
#'
#' @description
#' Hyperparameters subclass for GLMNET. `lambda.min` and `lambda.1se` are
#' runtime state written by the Tuner (from cv.glmnet), not settable
#' hyperparameters.
#'
#' @author EDG
#' @keywords internal
#' @noRd
GLMNETHyperparameters <- schema_class(
  name = "GLMNETHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("GLMNET"),
    alpha = prop_float(
      1,
      min = 0,
      max = 1,
      tunable = TRUE,
      description = "Elastic net mixing parameter (0 = ridge, 1 = lasso)."
    ),
    family = prop_string(
      NULL,
      enum = c(
        "gaussian",
        "binomial",
        "poisson",
        "multinomial",
        "cox",
        "mgaussian"
      ),
      nullable = TRUE,
      default_on_null = TRUE,
      description = "GLM family. Unset sets it from the outcome type."
    ),
    which_lambda_cv = prop_string(
      "lambda.1se",
      enum = c("lambda.1se", "lambda.min"),
      description = "Which cross-validated lambda to use for prediction."
    ),
    nlambda = prop_integer(
      100L,
      min = 1L,
      description = "Number of lambda values."
    ),
    lambda = prop_float(
      NULL,
      min = 0,
      nullable = TRUE,
      tunable = TRUE,
      tune_on_null = TRUE,
      description = "Regularization strength. Unset lets the backend's internal cross-validation determine it during tuning."
    ),
    penalty_factor = prop_float(
      NULL,
      min = 0,
      nullable = TRUE,
      vector = TRUE,
      description = "Penalty factor, one per design-matrix column (factors expanded to indicator columns). Unset uses 1 for every column."
    ),
    standardize = prop_boolean(
      TRUE,
      description = "Standardize features."
    ),
    intercept = prop_boolean(
      TRUE,
      description = "Include intercept."
    ),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    ),
    # Run state, written by the Tuner from cv.glmnet results.
    `lambda.min` = prop_state(prop_float(
      NULL,
      exclusive_min = 0,
      nullable = TRUE,
      description = "Lambda minimizing cross-validated error."
    )),
    `lambda.1se` = prop_state(prop_float(
      NULL,
      exclusive_min = 0,
      nullable = TRUE,
      description = "Largest lambda within one standard error of the minimum."
    ))
  ),
  reporting = list(primary = c("alpha", "lambda")),
  publication = SchemaPublication(
    role = "leaf",
    description = "Elastic net (glmnet).",
    order = 3L
  )
) # /rtemis::GLMNETHyperparameters


# %% setup_GLMNET ----
#' Setup GLMNET Hyperparameters
#'
#' Setup hyperparameters for GLMNET training.
#'
#' Get more information from [glmnet::glmnet].
#'
#' For a survival outcome, an unset `family` fits a Cox proportional hazards model.
#'
#' @param alpha (Tunable) Numeric \[0, 1\]: Elastic net mixing parameter.
#' @param family Optional Character \{"gaussian", "binomial", "poisson", "multinomial", "cox", "mgaussian"\}: Family. NULL = set from outcome type.
#' @param which_lambda_cv Character \{"lambda.1se", "lambda.min"\}: Which lambda to use for prediction.
#' @param nlambda Integer [1, Inf): Number of lambda values.
#' @param lambda (Tunable) Optional Numeric [0, Inf): Regularization strength. NULL = determined by cv.glmnet during tuning.
#' @param penalty_factor Optional Numeric [0, Inf) vector: Penalty factor for each design-matrix column (factors expanded to indicator columns). NULL uses 1 for every column.
#' @param standardize Logical: If TRUE, standardize features.
#' @param intercept Logical: If TRUE, include intercept.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return GLMNETHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' glm_hyperparams <- setup_GLMNET(alpha = 1, ifw = TRUE)
#' glm_hyperparams
setup_GLMNET <- function(
  # tunable
  alpha = 1,
  # fixed
  family = NULL,
  which_lambda_cv = "lambda.1se",
  nlambda = 100L,
  lambda = NULL,
  penalty_factor = NULL,
  standardize = TRUE,
  intercept = TRUE,
  ifw = FALSE
) {
  apply_setup_defaults(GLMNETHyperparameters)
  nlambda <- clean_posint(nlambda)
  GLMNETHyperparameters(
    alpha = alpha,
    family = family,
    which_lambda_cv = which_lambda_cv,
    nlambda = nlambda,
    lambda = lambda,
    penalty_factor = penalty_factor,
    standardize = standardize,
    intercept = intercept,
    ifw = ifw
  )
} # /rtemis::setup_GLMNET


# %% HALHyperparameters ----
#' @title HALHyperparameters
#'
#' @description
#' Hyperparameters subclass for the Highly Adaptive Lasso.
#'
#' `lambda` is not a hyperparameter here: `hal9001` selects it by
#' cross-validation inside the fit, so `cv_select` is a constant.
#'
#' `num_knots` is paired with `max_degree` in a way no property declaration
#' expresses, so the validator checks it. `reduce_basis` declares its dependence
#' on `smoothness_orders` as an `applies_when` gate, which the validator, the
#' tuning grid, and the published schema all read.
#'
#' @author EDG
#' @keywords internal
#' @noRd
HALHyperparameters <- schema_class(
  name = "HALHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("HAL"),
    max_degree = prop_integer(
      2L,
      min = 1L,
      tunable = TRUE,
      data_bound = "n_features",
      description = "Highest order of interaction among features that a basis function may represent."
    ),
    smoothness_orders = prop_integer(
      1L,
      min = 0L,
      max = 9L,
      tunable = TRUE,
      description = "Smoothness of the basis functions: 0 fits zero-order indicators, 1 piecewise linear splines, higher values higher-order splines."
    ),
    num_knots = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      vector = TRUE,
      description = "Number of knots per interaction degree, one value per degree, non-increasing. Unset generates them from max_degree and smoothness_orders."
    ),
    reduce_basis = prop_float(
      NULL,
      exclusive_min = 0,
      max = 1,
      nullable = TRUE,
      tunable = TRUE,
      applies_when = list(smoothness_orders = 0L),
      description = "Minimum proportion of cases a basis function must be non-zero in to be kept. Unset uses the backend default of 1/sqrt(n)."
    ),
    max_basis = prop_integer(
      5000000L,
      min = 1L,
      description = "Largest projected basis-function count that will be fit. Training aborts above it rather than enumerating a basis that will not finish."
    ),
    cv_select = prop_const(
      TRUE,
      description = "Select lambda by cross-validation inside the fit; determined by the class."
    ),
    use_min = prop_boolean(
      TRUE,
      description = "Select lambda.min from the internal cross-validation. Disabling it selects the more heavily penalized lambda.1se."
    ),
    nfolds = prop_integer(
      10L,
      min = 3L,
      description = "Number of folds of the internal cross-validation that selects lambda."
    ),
    seed = prop_integer(
      NULL,
      nullable = TRUE,
      description = "Random seed for the internal cross-validation's fold assignment. Unset leaves it drawn from the ambient RNG."
    ),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    )
  ),
  validator = function(self) check_applies_when(self),
  rules = list(
    LengthMatches(
      id = "hal.knots-degree",
      values = "num_knots",
      count = "max_degree",
      message = "num_knots must have one value per interaction degree; leave it unset while tuning max_degree."
    ),
    NonIncreasing(
      id = "hal.knots-order",
      property = "num_knots",
      message = "num_knots must be non-increasing across interaction degrees."
    )
  ),
  reporting = list(
    primary = c(
      "max_degree",
      "smoothness_orders",
      "num_knots",
      "reduce_basis"
    )
  ),
  publication = SchemaPublication(
    role = "leaf",
    description = "Highly Adaptive Lasso (hal9001).",
    order = 20L
  )
) # /rtemis::HALHyperparameters


# %% setup_HAL ----
#' Setup HAL Hyperparameters
#'
#' Setup hyperparameters for Highly Adaptive Lasso training.
#'
#' Both outcome types are fit with [hal9001::fit_hal], which spans the outcome
#' with a basis of indicator or spline terms over every interaction of the
#' features up to `max_degree`, then fits a lasso over that basis.
#' Regression uses the gaussian family, binary classification the binomial one;
#' `hal9001` has no multinomial family, so multiclass classification is not
#' supported.
#'
#' `lambda` is selected by cross-validation inside the fit and is not a search
#' dimension. `seed` fixes that cross-validation's fold assignment; `nfolds`
#' and `use_min` control it.
#'
#' `hal9001` takes a numeric matrix, so factors are one-hot encoded first and
#' the encoder is re-applied at predict time.
#'
#' Scaling: the basis has one function per knot per feature subset, so its size
#' grows as `C(n_features, max_degree)` and, through the knots, with the number
#' of cases, making the lasso that follows quadratic in the number of cases.
#' Training projects the basis size before fitting, reports it at
#' `verbosity >= 1`, warns above one million, and aborts above `max_basis`.
#' `max_degree` has the largest effect on that count, followed by
#' `num_knots`.
#'
#' `get_varimp()` reports two measures, both aggregated over the basis
#' functions that involve each feature:
#' - `importance`: the sum of the absolute values of their non-zero
#'   coefficients.
#' - `max_coefficient`: the largest single such absolute coefficient,
#'   separating a feature carried by one strong term from one carried by many
#'   weak ones.
#'
#' `plot_varimp(mod, measure = "max_coefficient")` plots the second; the first
#' is the default. Both read coefficients on the scale of the basis functions.
#' At `smoothness_orders = 0` the basis is made of indicators, so the
#' coefficients are unit-free and directly comparable across features; at
#' higher orders each basis function carries the units of its feature, so scale
#' the features first if they are not already comparable.
#'
#' @param max_degree (Tunable) Integer [1, Inf): Highest order of interaction among features that a basis function may represent.
#' @param smoothness_orders (Tunable) Integer \[0, 9\]: Smoothness of the basis functions: 0 fits zero-order indicators, 1 piecewise linear splines, higher values higher-order splines.
#' @param reduce_basis (Tunable) Optional Numeric (0, 1]: Minimum proportion of cases a basis function must be non-zero in to be kept. Applies only when `smoothness_orders` is 0; a search that also covers higher orders drops it from those grid cells.
#' @param num_knots Optional Integer [1, Inf) vector: Number of knots per interaction degree, one value per degree, non-increasing. NULL generates them from max_degree and smoothness_orders.
#' @param use_min Logical: If TRUE, select `lambda.min` from the internal cross-validation; if FALSE, the more heavily penalized `lambda.1se`.
#' @param nfolds Integer [3, Inf): Number of folds of the internal cross-validation that selects lambda.
#' @param max_basis Integer [1, Inf): Largest projected basis-function count that will be fit.
#' @param seed Optional Integer: Random seed for the internal cross-validation's fold assignment. NULL leaves it drawn from the ambient RNG.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return HALHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' hal_hyperparams <- setup_HAL(max_degree = 1L)
#' hal_hyperparams
setup_HAL <- function(
  # tunable
  max_degree = 2L,
  smoothness_orders = 1L,
  reduce_basis = NULL,
  # fixed
  num_knots = NULL,
  use_min = TRUE,
  nfolds = 10L,
  max_basis = 5000000L,
  seed = NULL,
  ifw = FALSE
) {
  apply_setup_defaults(HALHyperparameters)
  max_degree <- clean_posint(max_degree)
  smoothness_orders <- clean_int(smoothness_orders)
  num_knots <- clean_posint(num_knots)
  nfolds <- clean_posint(nfolds)
  max_basis <- clean_posint(max_basis)
  seed <- clean_int(seed)
  HALHyperparameters(
    max_degree = max_degree,
    smoothness_orders = smoothness_orders,
    num_knots = num_knots,
    reduce_basis = reduce_basis,
    max_basis = max_basis,
    use_min = use_min,
    nfolds = nfolds,
    seed = seed,
    ifw = ifw
  )
} # /rtemis::setup_HAL


# %% MonotonicHALHyperparameters ----
#' @title MonotonicHALHyperparameters
#'
#' @description
#' Hyperparameters subclass for the shape-constrained Highly Adaptive Lasso.
#'
#' Three invariants distinguish this class from `HALHyperparameters`: the
#' interaction degree is 1, the fit is monotonic non-decreasing in every
#' feature, and there is no basis-size limit. None of the three is a property,
#' so every configuration of this class produces a monotonic, degree-1 fit.
#'
#' `lambda` is not a hyperparameter here: `hal9001` selects it by
#' cross-validation inside the fit, so `cv_select` is a constant.
#'
#' `reduce_basis` declares its dependence on `smoothness_orders` as an
#' `applies_when` gate, which the validator, the tuning grid, and the published
#' schema all read.
#'
#' @author EDG
#' @keywords internal
#' @noRd
MonotonicHALHyperparameters <- schema_class(
  name = "MonotonicHALHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("MonotonicHAL"),
    smoothness_orders = prop_integer(
      1L,
      min = 0L,
      max = 1L,
      tunable = TRUE,
      description = "Smoothness of the basis functions: 0 fits zero-order indicators and yields a step function, 1 fits piecewise linear splines and yields a continuous one."
    ),
    num_knots = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      description = "Number of knots spanning each feature. Unset generates them from smoothness_orders."
    ),
    reduce_basis = prop_float(
      NULL,
      exclusive_min = 0,
      max = 1,
      nullable = TRUE,
      tunable = TRUE,
      applies_when = list(smoothness_orders = 0L),
      description = "Minimum proportion of cases a basis function must be non-zero in to be kept. Unset uses the backend default of 1/sqrt(n)."
    ),
    penalized = prop_boolean(
      TRUE,
      description = "Apply the lasso penalty to the basis functions. Disabling it removes the penalty, making the fit the non-parametric maximum likelihood estimate over the monotonic class."
    ),
    cv_select = prop_const(
      TRUE,
      description = "Select lambda by cross-validation inside the fit; determined by the class."
    ),
    use_min = prop_boolean(
      TRUE,
      description = "Select lambda.min from the internal cross-validation. Disabling it selects the more heavily penalized lambda.1se."
    ),
    nfolds = prop_integer(
      10L,
      min = 3L,
      description = "Number of folds of the internal cross-validation that selects lambda."
    ),
    seed = prop_integer(
      NULL,
      nullable = TRUE,
      description = "Random seed for the internal cross-validation's fold assignment. Unset leaves it drawn from the ambient RNG."
    ),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    )
  ),
  validator = function(self) {
    # The backend applies the basis reduction only to the zero-order basis and
    # warns that it dropped the request otherwise, which @reduce_basis declares
    # as an `applies_when` gate.
    check_applies_when(self)
  },
  reporting = list(
    primary = c(
      "smoothness_orders",
      "num_knots",
      "reduce_basis"
    )
  ),
  publication = SchemaPublication(
    role = "leaf",
    description = "Monotonic Highly Adaptive Lasso (hal9001).",
    order = 21L
  )
) # /rtemis::MonotonicHALHyperparameters


# %% setup_MonotonicHAL ----
#' Setup MonotonicHAL Hyperparameters
#'
#' Setup hyperparameters for monotonic Highly Adaptive Lasso training.
#'
#' A Highly Adaptive Lasso restricted to additive, monotonic non-decreasing
#' fits. [hal9001::fit_hal] is given a formula that constrains every basis
#' function's coefficient to be non-negative, and the interaction degree is
#' fixed at 1. Regression uses the gaussian family, binary classification the
#' binomial one; `hal9001` has no multinomial family, so multiclass
#' classification is not supported.
#'
#' The intended use is probability calibration, where the single feature is a
#' classifier's score. A non-decreasing calibration map preserves the ranking
#' of scores, and so AUC. Pass it to [calibrate] to use it instead of the
#' default calibrator.
#'
#' Relative to `Isotonic`, which is another monotonic calibrator, this fits on
#' the logit scale, so it does not saturate at 0 and 1 as the boundary bins of
#' isotonic regression do; it can round to an endpoint in double precision
#' when the input scores are extreme. At `smoothness_orders = 1` it
#' is strictly increasing rather than a step function, so it introduces no ties
#' and leaves AUC unchanged.
#'
#' `smoothness_orders` 0 fits indicator basis functions and yields a step
#' function; 1 fits piecewise linear splines and yields a continuous map.
#'
#' `penalized = FALSE` removes the lasso penalty, giving the non-parametric
#' maximum likelihood estimate over the monotonic class. Combined with
#' `smoothness_orders = 0` that is isotonic regression, up to the logit-scale
#' parameterization.
#'
#' `lambda` is selected by cross-validation inside the fit and is not a search
#' dimension. `seed` fixes that cross-validation's fold assignment; `nfolds`
#' and `use_min` control it. `nfolds` is an upper bound: training uses at most
#' as many folds as the data supports at three cases each, and reports the
#' number at `verbosity >= 1`.
#'
#' `get_varimp()` reports the same two measures as `setup_HAL`, `importance`
#' and `max_coefficient`.
#'
#' @param smoothness_orders (Tunable) Integer \[0, 1\]: Smoothness of the basis functions: 0 fits zero-order indicators and yields a step function, 1 fits piecewise linear splines and yields a continuous one.
#' @param reduce_basis (Tunable) Optional Numeric (0, 1]: Minimum proportion of cases a basis function must be non-zero in to be kept. Applies only when `smoothness_orders` is 0; a search that also covers higher orders drops it from those grid cells.
#' @param num_knots Optional Integer [1, Inf): Number of knots spanning each feature. NULL generates them from smoothness_orders.
#' @param penalized Logical: If TRUE, apply the lasso penalty to the basis functions; if FALSE, remove it.
#' @param use_min Logical: If TRUE, select `lambda.min` from the internal cross-validation; if FALSE, the more heavily penalized `lambda.1se`.
#' @param nfolds Integer [3, Inf): Largest number of folds of the internal cross-validation that selects lambda.
#' @param seed Optional Integer: Random seed for the internal cross-validation's fold assignment. NULL leaves it drawn from the ambient RNG.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return MonotonicHALHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' monotonichal_hyperparams <- setup_MonotonicHAL(smoothness_orders = 0L)
#' monotonichal_hyperparams
setup_MonotonicHAL <- function(
  # tunable
  smoothness_orders = 1L,
  reduce_basis = NULL,
  # fixed
  num_knots = NULL,
  penalized = TRUE,
  use_min = TRUE,
  nfolds = 10L,
  seed = NULL,
  ifw = FALSE
) {
  apply_setup_defaults(MonotonicHALHyperparameters)
  smoothness_orders <- clean_int(smoothness_orders)
  num_knots <- clean_posint(num_knots)
  nfolds <- clean_posint(nfolds)
  seed <- clean_int(seed)
  MonotonicHALHyperparameters(
    smoothness_orders = smoothness_orders,
    num_knots = num_knots,
    reduce_basis = reduce_basis,
    penalized = penalized,
    use_min = use_min,
    nfolds = nfolds,
    seed = seed,
    ifw = ifw
  )
} # /rtemis::setup_MonotonicHAL


# %% lightgbm_objective_props ----
#' Objective-specific LightGBM hyperparameters
#'
#' @description
#' The properties that parameterize a LightGBM objective, shared by the four
#' algorithms `lightgbm::lgb.train()` backs.
#'
#' @details
#' One backend behind four wrappers: a property that applies to any LightGBM
#' fit is declared once and spliced into each class that uses it. The
#' properties come from a factory because S7 constructs an inherited property
#' with the *parent's* default whatever a subclass redeclares; a factory lets
#' each class declare its own default.
#' `prop_metrics_sample()` and `prop_conformal_alpha()` share declarations the
#' same way.
#'
#' Every property here is nullable and unset by default, meaning "whatever
#' LightGBM's own default is", so the published defaults follow the installed
#' backend. The four `train_*` functions drop NULL entries before the call,
#' since LightGBM reads a NULL as an empty value and range-checks it
#' (`alpha = NULL` aborts with `Check failed: (alpha) > (0.0)`).
#'
#' The parameters tied to an objective a user must choose are gated on
#' `objective` with `applies_when`, so setting one without naming the objective
#' it belongs to is an error. The three that apply to the objectives rtemis
#' resolves on its own -- `sigmoid`, `boost_from_average`, `reg_sqrt` -- are
#' ungated, so they can be set without restating the resolved objective.
#'
#' @param alpha Logical: Include `alpha`. FALSE on `LightRuleFit`, where the
#' name is its GLMNET step's elastic-net mixing parameter.
#'
#' @return Named list of S7 properties.
#'
#' @author EDG
#' @keywords internal
#' @noRd
lightgbm_objective_props <- function(alpha = TRUE) {
  props <- list(
    # LightGBM spells the huber and quantile level `alpha` and admits no alias,
    # so the property uses the backend's name.
    alpha = prop_float(
      NULL,
      exclusive_min = 0,
      nullable = TRUE,
      tunable = TRUE,
      applies_when = list(objective = c("huber", "quantile")),
      description = "Huber delta or quantile level. Unset uses LightGBM's default of 0.9."
    ),
    tweedie_variance_power = prop_float(
      NULL,
      min = 1,
      exclusive_max = 2,
      nullable = TRUE,
      tunable = TRUE,
      applies_when = list(objective = "tweedie"),
      description = "Tweedie power: 1 is Poisson-like, near 2 is gamma-like. Unset uses LightGBM's default of 1.5."
    ),
    fair_c = prop_float(
      NULL,
      exclusive_min = 0,
      nullable = TRUE,
      tunable = TRUE,
      applies_when = list(objective = "fair"),
      description = "Fair loss scale. Unset uses LightGBM's default of 1."
    ),
    poisson_max_delta_step = prop_float(
      NULL,
      exclusive_min = 0,
      nullable = TRUE,
      tunable = TRUE,
      applies_when = list(objective = "poisson"),
      description = "Step cap safeguarding Poisson optimization. Unset uses LightGBM's default of 0.7."
    ),
    sigmoid = prop_float(
      NULL,
      exclusive_min = 0,
      nullable = TRUE,
      tunable = TRUE,
      description = "Sigmoid slope, for a binary or one-vs-all objective. Unset uses LightGBM's default of 1."
    ),
    boost_from_average = prop_boolean(
      NULL,
      nullable = TRUE,
      description = "Start boosting from the constant score that best fits the outcome under the objective, such as its mean for regression. Unset uses LightGBM's default of true."
    ),
    reg_sqrt = prop_boolean(
      NULL,
      nullable = TRUE,
      description = "Fit the square root of the outcome and square the prediction back, for the regression, regression_l1, fair, quantile or mape objective. Unset uses LightGBM's default of false."
    )
  )
  if (!alpha) {
    props[["alpha"]] <- NULL
  }
  prop_group(props, "objective")
} # /rtemis::lightgbm_objective_props


# %% lightgbm_regularization_props ----
#' Tree-growth regularization hyperparameters
#'
#' @description
#' What LightGBM requires of a split before it will make one, and what it does
#' to the leaf values afterwards.
#'
#' @details
#' Always in effect, so each carries LightGBM's own default as its value, and a
#' record such as `min_gain_to_split: 0` states what ran. The gated groups --
#' objective, DART, GOSS -- are unset by default, since a parameter that
#' applies only under a mode takes effect once that mode is chosen.
#'
#' `linear_lambda` is offered where `linear_tree` is, being the penalty on the
#' linear models it fits at the leaves.
#'
#' @param min_data_in_leaf Integer: Default for the minimum cases per leaf.
#' @param linear_lambda Logical: Include `linear_lambda`, for the classes that
#' declare `linear_tree`.
#'
#' @return Named list of S7 properties.
#'
#' @author EDG
#' @keywords internal
#' @noRd
lightgbm_regularization_props <- function(
  min_data_in_leaf = 20L,
  linear_lambda = TRUE
) {
  props <- list(
    min_data_in_leaf = prop_integer(
      min_data_in_leaf,
      min = 0L,
      tunable = TRUE,
      description = "Minimum number of cases in a leaf."
    ),
    min_sum_hessian_in_leaf = prop_float(
      1e-3,
      min = 0,
      tunable = TRUE,
      description = "Minimum sum of hessians in a leaf: the smooth counterpart of a case count."
    ),
    min_gain_to_split = prop_float(
      0,
      min = 0,
      tunable = TRUE,
      description = "Minimum loss reduction a split must produce for the split to be made."
    ),
    max_delta_step = prop_float(
      0,
      tunable = TRUE,
      description = "Cap on each leaf's output; 0 or less leaves it uncapped."
    ),
    path_smooth = prop_float(
      0,
      min = 0,
      tunable = TRUE,
      description = "Smooth each leaf towards its parent, more strongly the fewer cases it holds."
    ),
    extra_trees = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Choose one split threshold per feature at random rather than the best."
    ),
    extra_seed = prop_integer(
      6L,
      description = "Random seed for the thresholds `extra_trees` draws."
    ),
    # Gated, so nullable: NULL expresses that the property does not apply. The
    # members above are always in effect and carry LightGBM's defaults.
    linear_lambda = prop_float(
      NULL,
      min = 0,
      nullable = TRUE,
      tunable = TRUE,
      applies_when = list(linear_tree = TRUE),
      description = "L2 penalty on the linear models fitted at the leaves. Unset uses LightGBM's default of 0."
    )
  )
  if (!linear_lambda) {
    props[["linear_lambda"]] <- NULL
  }
  prop_group(props, "regularization")
} # /rtemis::lightgbm_regularization_props


# %% lightgbm_binning_props ----
#' Feature binning and missing-value hyperparameters
#'
#' @description
#' How LightGBM discretizes features before growing trees, and what it treats as
#' missing.
#'
#' @details
#' These are `lgb.Dataset` parameters. They reach the backend because
#' `lgb.train()` calls `data[["update_params"]]()` before `construct()`, and rtemis
#' passes it an unconstructed dataset; `prepare_lgb_data()` must leave the
#' dataset unconstructed for them to take effect.
#'
#' @return Named list of S7 properties.
#'
#' @author EDG
#' @keywords internal
#' @noRd
lightgbm_binning_props <- function() {
  prop_group(
    list(
      max_bin = prop_integer(
        255L,
        min = 2L,
        tunable = TRUE,
        description = "Most bins a feature is discretized into. Fewer is faster and more regularized."
      ),
      min_data_in_bin = prop_integer(
        3L,
        min = 1L,
        tunable = TRUE,
        description = "Minimum number of cases per bin."
      ),
      use_missing = prop_boolean(
        TRUE,
        description = "Handle missing values. Disabling it ignores them."
      ),
      zero_as_missing = prop_boolean(
        FALSE,
        description = "Treat zeros as missing, rather than only an explicit missing value."
      )
    ),
    "binning"
  )
} # /rtemis::lightgbm_binning_props


# %% lightgbm_categorical_props ----
#' Categorical-split hyperparameters
#'
#' @description
#' How LightGBM splits on a categorical feature, which it does natively rather
#' than by one-hot encoding.
#'
#' @details
#' rtemis passes `categorical_feature` when it builds the dataset, so every
#' wrapper can reach these. `max_cat_threshold` and `min_data_per_group` are
#' declared per class, their defaults differing by algorithm.
#'
#' @return Named list of S7 properties.
#'
#' @author EDG
#' @keywords internal
#' @noRd
lightgbm_categorical_props <- function() {
  prop_group(
    list(
      cat_l2 = prop_float(
        10,
        min = 0,
        tunable = TRUE,
        description = "L2 regularization on a categorical split."
      ),
      cat_smooth = prop_float(
        10,
        min = 0,
        tunable = TRUE,
        description = "Smoothing over categorical levels, which reduces the effect of rare ones."
      ),
      max_cat_to_onehot = prop_integer(
        4L,
        min = 1L,
        tunable = TRUE,
        description = "Below this many levels, split one-versus-rest rather than by partition."
      )
    ),
    "categorical"
  )
} # /rtemis::lightgbm_categorical_props


# %% lightgbm_early_stopping_props ----
#' Early-stopping hyperparameters beside the round count
#'
#' @description
#' How much better a round must be to count as an improvement.
#'
#' @details
#' For the two wrappers that stop early. A LightCART fit is one tree, and
#' LightRuleFit fixes its first stage's round count.
#'
#' @return Named list of S7 properties.
#'
#' @author EDG
#' @keywords internal
#' @noRd
lightgbm_early_stopping_props <- function() {
  prop_group(
    list(
      early_stopping_min_delta = prop_float(
        0,
        min = 0,
        tunable = TRUE,
        description = "Smallest improvement that resets the early-stopping counter."
      )
    ),
    "early_stopping"
  )
} # /rtemis::lightgbm_early_stopping_props


# %% lightgbm_determinism_props ----
#' Reproducibility hyperparameters
#'
#' @description
#' What makes two runs of one configuration agree.
#'
#' @details
#' `deterministic` costs speed and needs a row- or column-wise histogram forced,
#' which rtemis does by default (`force_col_wise = TRUE`). The seeds here are the
#' ones LightGBM derives per stage; the run's master seed is
#' `setup_FutureExecution(seed = )`.
#'
#' @return Named list of S7 properties.
#'
#' @author EDG
#' @keywords internal
#' @noRd
lightgbm_determinism_props <- function() {
  prop_group(
    list(
      deterministic = prop_boolean(
        FALSE,
        description = "Force reproducible results at some cost in speed. Requires a forced histogram direction."
      ),
      objective_seed = prop_integer(
        5L,
        description = "Random seed for the objective, where it draws."
      )
    ),
    "determinism"
  )
} # /rtemis::lightgbm_determinism_props


# %% lightgbm_execution_props ----
#' Execution hyperparameters
#'
#' @description
#' How LightGBM organizes the work, without changing what it fits -- except
#' `top_k`, which changes which splits the voting learner considers.
#'
#' @param top_k Logical: Include `top_k`, for the classes that declare
#' `tree_learner`.
#'
#' @return Named list of S7 properties.
#'
#' @author EDG
#' @keywords internal
#' @noRd
lightgbm_execution_props <- function(top_k = TRUE) {
  props <- list(
    force_row_wise = prop_boolean(
      FALSE,
      description = "Force row-wise histogram building. Cheaper in memory than column-wise, slower per iteration."
    ),
    histogram_pool_size = prop_float(
      -1,
      description = "Memory cap in MB for the histogram cache; -1 leaves it uncapped."
    ),
    top_k = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      tunable = TRUE,
      applies_when = list(tree_learner = "voting"),
      description = "Features each machine votes for in the voting tree learner. Unset uses LightGBM's default of 20."
    )
  )
  if (!top_k) {
    props[["top_k"]] <- NULL
  }
  prop_group(props, "execution")
} # /rtemis::lightgbm_execution_props


# %% lightgbm_bagging_props ----
#' Bagging hyperparameters beside the fraction and frequency
#'
#' @description
#' Per-class bagging rates and the bagging seed.
#'
#' @details
#' For the wrappers that bag: a LightCART fit is one tree on all of the data.
#' The per-class rates apply to classification only. That depends on the
#' outcome, which a property gate cannot read, so it is documented here.
#'
#' @return Named list of S7 properties.
#'
#' @author EDG
#' @keywords internal
#' @noRd
lightgbm_bagging_props <- function() {
  prop_group(
    list(
      pos_bagging_fraction = prop_float(
        1,
        exclusive_min = 0,
        max = 1,
        tunable = TRUE,
        description = "Fraction of positive cases sampled per tree, for a binary outcome."
      ),
      neg_bagging_fraction = prop_float(
        1,
        exclusive_min = 0,
        max = 1,
        tunable = TRUE,
        description = "Fraction of negative cases sampled per tree, for a binary outcome."
      ),
      bagging_seed = prop_integer(
        3L,
        description = "Random seed for bagging."
      )
    ),
    "bagging"
  )
} # /rtemis::lightgbm_bagging_props


# %% lightgbm_feature_sampling_props ----
#' Feature-sampling hyperparameters beside the fraction
#'
#' @description
#' Sampling features per node rather than per tree, and the seed that drives it.
#'
#' @return Named list of S7 properties.
#'
#' @author EDG
#' @keywords internal
#' @noRd
lightgbm_feature_sampling_props <- function() {
  prop_group(
    list(
      feature_fraction_bynode = prop_float(
        1,
        exclusive_min = 0,
        max = 1,
        tunable = TRUE,
        description = "Fraction of features sampled at each node, on top of the per-tree fraction."
      ),
      feature_fraction_seed = prop_integer(
        2L,
        description = "Random seed for feature sampling."
      )
    ),
    "feature_sampling"
  )
} # /rtemis::lightgbm_feature_sampling_props


# %% lightgbm_cegb_props ----
#' Cost-efficient gradient boosting hyperparameters
#'
#' @description
#' Trade split gain against a per-split and per-feature cost, so a model that
#' must be cheap to evaluate is fitted to that cost directly.
#'
#' @details
#' Applies in every boosting mode and in a single tree, since both mechanisms
#' act in split finding. The penalty scale is not comparable across modes:
#' under `gbdt` the trees after the first fit shrunken residuals, so split
#' gains are small and a fixed penalty has a large effect; under `rf` every
#' tree fits the full-scale outcome and the same penalty has a smaller effect.
#' A value tuned in one mode does not transfer to the other.
#'
#' @return Named list of S7 properties.
#'
#' @author EDG
#' @keywords internal
#' @noRd
lightgbm_cegb_props <- function() {
  prop_group(
    list(
      cegb_tradeoff = prop_float(
        1,
        min = 0,
        tunable = TRUE,
        description = "Overall multiplier on every cost-efficiency penalty below."
      ),
      cegb_penalty_split = prop_float(
        0,
        min = 0,
        tunable = TRUE,
        description = "Cost charged per split, in units of loss reduction."
      ),
      cegb_penalty_feature_lazy = prop_array(
        prop_float(0, min = 0, vector = TRUE, data_bound = "n_features"),
        nullable = TRUE,
        broadcast = TRUE,
        description = "Per-feature cost charged the first time a case uses it, one value per feature. Unset charges no cost."
      ),
      cegb_penalty_feature_coupled = prop_array(
        prop_float(0, min = 0, vector = TRUE, data_bound = "n_features"),
        nullable = TRUE,
        broadcast = TRUE,
        description = "Per-feature cost charged the first time any case uses it, one value per feature. Unset charges no cost."
      )
    ),
    "cegb"
  )
} # /rtemis::lightgbm_cegb_props


# %% lightgbm_quantized_props ----
#' Quantized-gradient training hyperparameters
#'
#' @description
#' Train on gradients discretized into a few bins, which is faster and does
#' change the fit.
#'
#' @return Named list of S7 properties.
#'
#' @author EDG
#' @keywords internal
#' @noRd
lightgbm_quantized_props <- function() {
  quantized <- list(use_quantized_grad = TRUE)
  prop_group(
    list(
      use_quantized_grad = prop_boolean(
        FALSE,
        description = "Discretize gradients before finding splits. Faster, and changes the fit."
      ),
      num_grad_quant_bins = prop_integer(
        NULL,
        min = 2L,
        nullable = TRUE,
        tunable = TRUE,
        applies_when = quantized,
        description = "Bins the gradients are discretized into. Unset uses LightGBM's default of 4."
      ),
      quant_train_renew_leaf = prop_boolean(
        NULL,
        nullable = TRUE,
        applies_when = quantized,
        description = "Recompute leaf values from the exact gradients after each iteration. Unset uses LightGBM's default of false."
      ),
      stochastic_rounding = prop_boolean(
        NULL,
        nullable = TRUE,
        applies_when = quantized,
        description = "Round gradients stochastically rather than to nearest. Unset uses LightGBM's default of true."
      )
    ),
    "quantized"
  )
} # /rtemis::lightgbm_quantized_props


# %% lightgbm_constraint_props ----
#' Structural constraint hyperparameters
#'
#' @description
#' Constraints on what the trees may express: monotone relationships,
#' permissible feature interactions, and per-feature split weighting.
#'
#' @details
#' Three of these are per-feature and carry `data_bound = "n_features"`, so a
#' form builder knows the data decides their length. `interaction_constraints`
#' is LightGBM's bracketed-groups string, passed through as written, so its
#' grammar is the backend's.
#'
#' rtemis ships MonotonicHAL as a whole algorithm for monotonicity; these are
#' LightGBM's own constraints, and the two are unrelated implementations of the
#' same idea.
#'
#' @return Named list of S7 properties.
#'
#' @author EDG
#' @keywords internal
#' @noRd
lightgbm_constraint_props <- function() {
  prop_group(
    list(
      monotone_constraints = prop_integer(
        NULL,
        min = -1L,
        max = 1L,
        nullable = TRUE,
        vector = TRUE,
        data_bound = "n_features",
        description = "Per-feature monotonicity: 1 increasing, -1 decreasing, 0 unconstrained. Unset constrains no feature."
      ),
      monotone_constraints_method = prop_string(
        NULL,
        enum = c("basic", "intermediate", "advanced"),
        nullable = TRUE,
        applies_when = list(monotone_constraints = c(-1L, 1L)),
        description = "How monotonicity is enforced: 'basic' is fastest, 'advanced' least restrictive. Unset uses LightGBM's default, basic."
      ),
      monotone_penalty = prop_float(
        NULL,
        min = 0,
        nullable = TRUE,
        tunable = TRUE,
        applies_when = list(monotone_constraints = c(-1L, 1L)),
        description = "Depth penalty on splits that would break monotonicity. Unset uses LightGBM's default of 0."
      ),
      interaction_constraints = prop_string(
        NULL,
        nullable = TRUE,
        description = "Feature groups permitted to interact, in LightGBM's own bracketed form, e.g. \"[0,1],[2,3]\". Unset permits every interaction."
      ),
      feature_contri = prop_float(
        NULL,
        nullable = TRUE,
        vector = TRUE,
        data_bound = "n_features",
        description = "Per-feature multiplier on split gain, one value per feature. Unset uses 1 for every feature."
      )
    ),
    "constraints"
  )
} # /rtemis::lightgbm_constraint_props


# %% lightgbm_boosting_props ----
#' Boosting mode and sampling strategy
#'
#' @description
#' Which algorithm LightGBM runs, and how it subsamples cases.
#'
#' @details
#' `boosting` selects gradient boosting, a random forest, or DART.
#' `data_sample_strategy` selects bagging or GOSS.
#'
#' Not for LightCART, which fits one tree, nor for LightRF, which pins
#' `boosting` to `"rf"` -- that constant is what makes it a random forest.
#'
#' @return Named list of S7 properties.
#'
#' @author EDG
#' @keywords internal
#' @noRd
lightgbm_boosting_props <- function() {
  prop_group(
    list(
      boosting = prop_string(
        "gbdt",
        enum = c("gbdt", "rf", "dart"),
        description = "Boosting algorithm: gradient boosting, random forest, or DART (dropout)."
      ),
      data_sample_strategy = prop_string(
        "bagging",
        enum = c("bagging", "goss"),
        description = "How cases are subsampled: at random, or by gradient magnitude (GOSS)."
      )
    ),
    "boosting"
  )
} # /rtemis::lightgbm_boosting_props


# %% lightgbm_dart_props ----
#' DART dropout hyperparameters
#'
#' @description
#' The dropout settings DART adds to gradient boosting.
#'
#' @details
#' Gated on `boosting = "dart"`, so setting one without selecting DART is an
#' error. Every one is unset by default,
#' meaning LightGBM's own default.
#'
#' @return Named list of S7 properties.
#'
#' @author EDG
#' @keywords internal
#' @noRd
lightgbm_dart_props <- function() {
  dart <- list(boosting = "dart")
  prop_group(
    list(
      drop_rate = prop_float(
        NULL,
        min = 0,
        max = 1,
        nullable = TRUE,
        tunable = TRUE,
        applies_when = dart,
        description = "Fraction of existing trees to drop per iteration. Unset uses LightGBM's default of 0.1."
      ),
      max_drop = prop_integer(
        NULL,
        nullable = TRUE,
        tunable = TRUE,
        applies_when = dart,
        description = "Most trees dropped in one iteration; 0 or less removes the cap. Unset uses LightGBM's default of 50."
      ),
      skip_drop = prop_float(
        NULL,
        min = 0,
        max = 1,
        nullable = TRUE,
        tunable = TRUE,
        applies_when = dart,
        description = "Probability of skipping dropout for an iteration. Unset uses LightGBM's default of 0.5."
      ),
      uniform_drop = prop_boolean(
        NULL,
        nullable = TRUE,
        tunable = TRUE,
        applies_when = dart,
        description = "Drop trees uniformly rather than weighted. Unset uses LightGBM's default of false."
      ),
      xgboost_dart_mode = prop_boolean(
        NULL,
        nullable = TRUE,
        tunable = TRUE,
        applies_when = dart,
        description = "Use the XGBoost DART normalization. Unset uses LightGBM's default of false."
      ),
      drop_seed = prop_integer(
        NULL,
        nullable = TRUE,
        applies_when = dart,
        description = "Random seed for choosing which trees to drop. Unset uses LightGBM's default of 4."
      )
    ),
    "dart"
  )
} # /rtemis::lightgbm_dart_props


# %% lightgbm_goss_props ----
#' GOSS sampling hyperparameters
#'
#' @description
#' The retain ratios Gradient-based One-Side Sampling keeps.
#'
#' @details
#' Gated on `data_sample_strategy = "goss"`. GOSS keeps every case with a large
#' gradient and samples the rest, so the two rates are what it retains from each
#' end; LightGBM requires their sum not to exceed 1, which the class validator
#' checks.
#'
#' @return Named list of S7 properties.
#'
#' @author EDG
#' @keywords internal
#' @noRd
lightgbm_goss_props <- function() {
  goss <- list(data_sample_strategy = "goss")
  prop_group(
    list(
      top_rate = prop_float(
        NULL,
        min = 0,
        max = 1,
        nullable = TRUE,
        tunable = TRUE,
        applies_when = goss,
        description = "Share of large-gradient cases retained. Unset uses LightGBM's default of 0.2."
      ),
      other_rate = prop_float(
        NULL,
        min = 0,
        max = 1,
        nullable = TRUE,
        tunable = TRUE,
        applies_when = goss,
        description = "Share of the remaining cases retained. Unset uses LightGBM's default of 0.1."
      )
    ),
    "goss"
  )
} # /rtemis::lightgbm_goss_props


# %% lightgbm_sampling_rules ----
#' Declare the sampling constraints shared by LightGBM-based learners
#' @return List of typed class rules.
#' @keywords internal
#' @noRd
lightgbm_sampling_rules <- function() {
  list(
    ForbidTogether(
      id = "lightgbm.goss-bagging",
      message = 'data_sample_strategy "goss" requires at least one bagging_fraction candidate equal to 1.',
      conditions = list(
        SchemaPredicate(property = "data_sample_strategy", equals = "goss"),
        SchemaPredicate(
          property = "bagging_fraction",
          exclusive_maximum = 1,
          quantifier = "all"
        )
      )
    ),
    SumBound(
      id = "lightgbm.goss-share",
      properties = c("top_rate", "other_rate"),
      maximum = 1,
      conditions = list(SchemaPredicate(
        property = "data_sample_strategy",
        equals = "goss"
      )),
      message = "The smallest candidate values of top_rate and other_rate must sum to at most 1 for GOSS."
    )
  )
}


# %% LightCARTHyperparameters ----
#' @title LightCARTHyperparameters
#'
#' @description
#' Hyperparameters subclass for LightCART.
#'
#' @author EDG
#' @keywords internal
#' @noRd
LightCARTHyperparameters <- schema_class(
  name = "LightCARTHyperparameters",
  parent = Hyperparameters,
  properties = c(
    list(
      algorithm = prop_algorithm("LightCART"),
      force_col_wise = prop_boolean(
        TRUE,
        description = "Force column-wise histogram building (CPU only)."
      ),
      feature_fraction = prop_float(
        1.0,
        exclusive_min = 0,
        max = 1,
        tunable = TRUE,
        description = "Fraction of features sampled per tree."
      ),
      num_leaves = prop_integer(
        32L,
        min = 1L,
        tunable = TRUE,
        description = "Maximum number of leaves in one tree."
      ),
      max_depth = prop_integer(
        -1L,
        tunable = TRUE,
        description = "Maximum tree depth. -1 = no limit."
      ),
      lambda_l1 = prop_float(
        0,
        min = 0,
        tunable = TRUE,
        description = "L1 regularization."
      ),
      lambda_l2 = prop_float(
        0,
        min = 0,
        tunable = TRUE,
        description = "L2 regularization."
      ),
      max_cat_threshold = prop_integer(
        32L,
        min = 1L,
        tunable = TRUE,
        description = "Maximum number of split points for categorical features."
      ),
      min_data_per_group = prop_integer(
        100L,
        min = 1L,
        tunable = TRUE,
        description = "Minimum number of cases per categorical group."
      ),
      linear_tree = prop_boolean(
        FALSE,
        tunable = TRUE,
        description = "Fit linear models at leaves."
      ),
      objective = prop_string(
        NULL,
        nullable = TRUE,
        default_on_null = TRUE,
        description = "LightGBM objective. Unset sets it from the outcome type."
      ),
      ifw = prop_boolean(
        FALSE,
        tunable = TRUE,
        description = "Inverse Frequency Weighting in classification."
      )
    ),
    lightgbm_objective_props(),
    lightgbm_regularization_props(),
    lightgbm_binning_props(),
    lightgbm_categorical_props(),
    lightgbm_determinism_props(),
    lightgbm_execution_props(top_k = FALSE),
    lightgbm_feature_sampling_props(),
    lightgbm_cegb_props(),
    lightgbm_quantized_props(),
    lightgbm_constraint_props()
  ),
  # Reads each property's `applies_when` spec, which is what gates the
  # objective-specific parameters on `objective`. Spec-driven, so it declares
  # no rule the schema does not already publish.
  validator = function(self) {
    check_applies_when(self)
  },
  reporting = list(
    primary = c(
      "num_leaves",
      "max_depth",
      "min_data_in_leaf",
      "lambda_l1",
      "lambda_l2"
    )
  ),
  publication = SchemaPublication(
    role = "leaf",
    description = "Single LightGBM tree (CART mode).",
    order = 11L
  )
) # /rtemis::LightCARTHyperparameters


# %% setup_LightCART ----
#' Setup LightCART Hyperparameters
#'
#' Setup hyperparameters for LightCART training.
#'
#' Get more information from [lightgbm::lgb.train].
#'
#' @param num_leaves (Tunable) Integer [1, Inf): Maximum number of leaves in one tree.
#' @param max_depth (Tunable) Integer: Maximum depth of trees. -1 = no limit.
#' @param lambda_l1 (Tunable) Numeric [0, Inf): L1 regularization.
#' @param lambda_l2 (Tunable) Numeric [0, Inf): L2 regularization.
#' @param max_cat_threshold (Tunable) Integer [1, Inf): Maximum number of categories for categorical features.
#' @param min_data_per_group (Tunable) Integer [1, Inf): Minimum number of observations per categorical group.
#' @param linear_tree (Tunable) Logical: If TRUE, use linear trees.
#' @param objective Optional Character: Objective function. NULL = set from outcome type.
#' @param force_col_wise Logical: Force column-wise histogram building (CPU only).
#' @param feature_fraction (Tunable) Numeric (0, 1]: Fraction of features sampled per tree.
#' @param feature_fraction_bynode (Tunable) Numeric (0, 1]: Fraction of features sampled
#' at each node, on top of the per-tree fraction.
#' @param feature_fraction_seed Integer: Random seed for feature sampling.
#' @param deterministic Logical: Force reproducible results at some cost in speed.
#' @param objective_seed Integer: Random seed for the objective, where it draws.
#' @param force_row_wise Logical: Force row-wise histogram building. Cheaper in memory
#' than column-wise, slower per iteration.
#' @param histogram_pool_size Numeric: Memory cap in MB for the histogram cache; -1
#' leaves it uncapped.
#' @param cegb_tradeoff (Tunable) Numeric [0, Inf): Overall multiplier on every
#' cost-efficiency penalty. Its scale is not comparable between boosting modes.
#' @param cegb_penalty_split (Tunable) Numeric [0, Inf): Cost charged per split, in units
#' of loss reduction.
#' @param cegb_penalty_feature_lazy Optional List: Per-feature cost charged the first
#' time a case uses it, in \[0, Inf). One vector applied to every tree, or one vector
#' per tree. NULL charges no cost.
#' @param cegb_penalty_feature_coupled Optional List: Per-feature cost charged the first
#' time any case uses it, in \[0, Inf). One vector applied to every tree, or one vector
#' per tree. NULL charges no cost.
#' @param use_quantized_grad Logical: Discretize gradients before finding splits. Faster,
#' and changes the fit.
#' @param num_grad_quant_bins (Tunable) Optional Integer [2, Inf): Bins the gradients are
#' discretized into. Requires `use_quantized_grad = TRUE`. NULL uses LightGBM's default of 4.
#' @param quant_train_renew_leaf Optional Logical: Recompute leaf values from the exact
#' gradients after each iteration. Requires `use_quantized_grad = TRUE`. NULL uses
#' LightGBM's default of FALSE.
#' @param stochastic_rounding Optional Logical: Round gradients stochastically rather than
#' to nearest. Requires `use_quantized_grad = TRUE`. NULL uses LightGBM's default of TRUE.
#' @param monotone_constraints Optional Integer \[-1, 1\] vector: Per-feature
#' monotonicity: 1 increasing, -1 decreasing, 0 unconstrained. One value per feature. NULL constrains no feature.
#' @param monotone_constraints_method Optional Character \{"basic", "intermediate",
#' "advanced"\}: How monotonicity is enforced. Requires `monotone_constraints`. NULL uses LightGBM's default, "basic".
#' @param monotone_penalty (Tunable) Optional Numeric [0, Inf): Depth penalty on splits
#' that would break monotonicity. Requires `monotone_constraints`. NULL uses LightGBM's
#' default of 0.
#' @param interaction_constraints Optional Character: Feature groups permitted to interact,
#' in LightGBM's own bracketed form, e.g. "\[0,1\],\[2,3\]". NULL permits every interaction.
#' @param feature_contri Optional Numeric vector: Per-feature multiplier on split gain,
#' one value per feature. NULL uses 1 for every feature.
#' @param min_data_in_leaf (Tunable) Integer [0, Inf): Minimum number of cases in a leaf.
#' @param min_sum_hessian_in_leaf (Tunable) Numeric [0, Inf): Minimum sum of hessians in a
#' leaf: the smooth counterpart of a case count.
#' @param min_gain_to_split (Tunable) Numeric [0, Inf): Minimum loss reduction a split must
#' produce for the split to be made.
#' @param max_delta_step (Tunable) Numeric: Cap on each leaf's output; 0 or less leaves it
#' uncapped.
#' @param path_smooth (Tunable) Numeric [0, Inf): Smooth each leaf towards its parent, more
#' strongly the fewer cases it holds.
#' @param extra_trees (Tunable) Logical: Choose one split threshold per feature at random
#' rather than the best.
#' @param extra_seed Integer: Random seed for the thresholds `extra_trees` draws.
#' @param linear_lambda (Tunable) Optional Numeric [0, Inf): L2 penalty on the linear models
#' fitted at the leaves. Requires `linear_tree = TRUE`. NULL uses LightGBM's default of 0.
#' @param max_bin (Tunable) Integer [2, Inf): Most bins a feature is discretized into. Fewer
#' is faster and more regularized.
#' @param min_data_in_bin (Tunable) Integer [1, Inf): Minimum number of cases per bin.
#' @param use_missing Logical: Handle missing values. FALSE ignores them.
#' @param zero_as_missing Logical: Treat zeros as missing, rather than only NA.
#' @param cat_l2 (Tunable) Numeric [0, Inf): L2 regularization on a categorical split.
#' @param cat_smooth (Tunable) Numeric [0, Inf): Smoothing over categorical levels, which
#' reduces the effect of rare ones.
#' @param max_cat_to_onehot (Tunable) Integer [1, Inf): Below this many levels, split
#' one-versus-rest rather than by partition.
#' @param alpha (Tunable) Optional Numeric (0, Inf): Huber delta or quantile level.
#' Requires `objective` to be "huber" or "quantile". NULL uses LightGBM's default of
#' 0.9.
#' @param tweedie_variance_power (Tunable) Optional Numeric [1, 2): Tweedie power: 1 is
#' Poisson-like, near 2 is gamma-like. Requires `objective = "tweedie"`. NULL uses
#' LightGBM's default of 1.5.
#' @param fair_c (Tunable) Optional Numeric (0, Inf): Fair loss scale. Requires
#' `objective = "fair"`. NULL uses LightGBM's default of 1.
#' @param poisson_max_delta_step (Tunable) Optional Numeric (0, Inf): Step cap
#' safeguarding Poisson optimization. Requires `objective = "poisson"`. NULL uses
#' LightGBM's default of 0.7.
#' @param sigmoid (Tunable) Optional Numeric (0, Inf): Sigmoid slope, for a binary or
#' one-vs-all objective. NULL uses LightGBM's default of 1.
#' @param boost_from_average Optional Logical: Start boosting from the constant score that
#' best fits the outcome under the objective, such as its mean for regression. NULL uses
#' LightGBM's default of TRUE.
#' @param reg_sqrt Optional Logical: Fit the square root of the outcome and square the
#' prediction back, for the "regression", "regression_l1", "fair", "quantile" or "mape"
#' objective. NULL uses LightGBM's default of FALSE.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return LightCARTHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' lightcart_hyperparams <- setup_LightCART(num_leaves = 32L, ifw = FALSE)
#' lightcart_hyperparams
setup_LightCART <- function(
  num_leaves = 32L,
  max_depth = -1L,
  lambda_l1 = 0,
  lambda_l2 = 0,
  max_cat_threshold = 32L,
  min_data_per_group = 100L,
  linear_tree = FALSE,
  objective = NULL,
  force_col_wise = TRUE,
  feature_fraction = 1.0,
  feature_fraction_bynode = 1,
  feature_fraction_seed = 2L,
  deterministic = FALSE,
  objective_seed = 5L,
  force_row_wise = FALSE,
  histogram_pool_size = -1,
  cegb_tradeoff = 1,
  cegb_penalty_split = 0,
  cegb_penalty_feature_lazy = NULL,
  cegb_penalty_feature_coupled = NULL,
  use_quantized_grad = FALSE,
  num_grad_quant_bins = NULL,
  quant_train_renew_leaf = NULL,
  stochastic_rounding = NULL,
  monotone_constraints = NULL,
  monotone_constraints_method = NULL,
  monotone_penalty = NULL,
  interaction_constraints = NULL,
  feature_contri = NULL,
  min_data_in_leaf = 20L,
  min_sum_hessian_in_leaf = 1e-3,
  min_gain_to_split = 0,
  max_delta_step = 0,
  path_smooth = 0,
  extra_trees = FALSE,
  extra_seed = 6L,
  linear_lambda = NULL,
  max_bin = 255L,
  min_data_in_bin = 3L,
  use_missing = TRUE,
  zero_as_missing = FALSE,
  cat_l2 = 10,
  cat_smooth = 10,
  max_cat_to_onehot = 4L,
  alpha = NULL,
  tweedie_variance_power = NULL,
  fair_c = NULL,
  poisson_max_delta_step = NULL,
  sigmoid = NULL,
  boost_from_average = NULL,
  reg_sqrt = NULL,
  ifw = FALSE
) {
  apply_setup_defaults(LightCARTHyperparameters)
  num_leaves <- clean_posint(num_leaves)
  max_depth <- clean_int(max_depth)
  min_data_in_leaf <- clean_posint(min_data_in_leaf)
  max_cat_threshold <- clean_posint(max_cat_threshold)
  min_data_per_group <- clean_posint(min_data_per_group)
  LightCARTHyperparameters(
    num_leaves = num_leaves,
    max_depth = max_depth,
    lambda_l1 = lambda_l1,
    lambda_l2 = lambda_l2,
    max_cat_threshold = max_cat_threshold,
    min_data_per_group = min_data_per_group,
    linear_tree = linear_tree,
    objective = objective,
    force_col_wise = force_col_wise,
    feature_fraction = feature_fraction,
    feature_fraction_bynode = feature_fraction_bynode,
    feature_fraction_seed = feature_fraction_seed,
    deterministic = deterministic,
    objective_seed = objective_seed,
    force_row_wise = force_row_wise,
    histogram_pool_size = histogram_pool_size,
    cegb_tradeoff = cegb_tradeoff,
    cegb_penalty_split = cegb_penalty_split,
    cegb_penalty_feature_lazy = cegb_penalty_feature_lazy,
    cegb_penalty_feature_coupled = cegb_penalty_feature_coupled,
    use_quantized_grad = use_quantized_grad,
    num_grad_quant_bins = num_grad_quant_bins,
    quant_train_renew_leaf = quant_train_renew_leaf,
    stochastic_rounding = stochastic_rounding,
    monotone_constraints = monotone_constraints,
    monotone_constraints_method = monotone_constraints_method,
    monotone_penalty = monotone_penalty,
    interaction_constraints = interaction_constraints,
    feature_contri = feature_contri,
    min_data_in_leaf = min_data_in_leaf,
    min_sum_hessian_in_leaf = min_sum_hessian_in_leaf,
    min_gain_to_split = min_gain_to_split,
    max_delta_step = max_delta_step,
    path_smooth = path_smooth,
    extra_trees = extra_trees,
    extra_seed = extra_seed,
    linear_lambda = linear_lambda,
    max_bin = max_bin,
    min_data_in_bin = min_data_in_bin,
    use_missing = use_missing,
    zero_as_missing = zero_as_missing,
    cat_l2 = cat_l2,
    cat_smooth = cat_smooth,
    max_cat_to_onehot = max_cat_to_onehot,
    alpha = alpha,
    tweedie_variance_power = tweedie_variance_power,
    fair_c = fair_c,
    poisson_max_delta_step = poisson_max_delta_step,
    sigmoid = sigmoid,
    boost_from_average = boost_from_average,
    reg_sqrt = reg_sqrt,
    ifw = ifw
  )
} # /rtemis::setup_LightCART


# %% LightRFHyperparameters ----
#' @title LightRFHyperparameters
#'
#' @description
#' Hyperparameters subclass for LightRF (LightGBM random forest mode).
#'
#' @author EDG
#' @keywords internal
#' @noRd
LightRFHyperparameters <- schema_class(
  name = "LightRFHyperparameters",
  parent = Hyperparameters,
  properties = c(
    list(
      algorithm = prop_algorithm("LightRF"),
      # Constants: these four make lightgbm train a random forest, so the class
      # fixes them.
      boosting = prop_const(
        "rf",
        description = "Boosting type. 'rf' is what makes LightGBM a random forest."
      ),
      learning_rate = prop_const(
        1,
        description = "Learning rate. No effect in 'rf' mode; set for clarity."
      ),
      bagging_freq = prop_const(
        1L,
        description = "Bagging frequency."
      ),
      early_stopping_rounds = prop_const(
        -1L,
        description = "Early stopping rounds. -1 disables early stopping."
      ),
      nrounds = prop_integer(
        500L,
        min = 1L,
        tunable = TRUE,
        description = "Number of boosting rounds (trees)."
      ),
      num_leaves = prop_integer(
        4096L,
        min = 1L,
        tunable = TRUE,
        description = "Maximum number of leaves per tree."
      ),
      max_depth = prop_integer(
        -1L,
        tunable = TRUE,
        description = "Maximum tree depth. -1 = no limit."
      ),
      feature_fraction = prop_float(
        NULL,
        exclusive_min = 0,
        max = 1,
        nullable = TRUE,
        tunable = TRUE,
        description = "Fraction of features sampled per tree. Unset uses sqrt(n_features)/n_features for classification and 0.33 for regression."
      ),
      bagging_fraction = prop_float(
        0.623,
        exclusive_min = 0,
        max = 1,
        tunable = TRUE,
        description = "Fraction of cases sampled per tree (bagging fraction)."
      ),
      lambda_l1 = prop_float(
        0,
        min = 0,
        tunable = TRUE,
        description = "L1 regularization."
      ),
      lambda_l2 = prop_float(
        0,
        min = 0,
        tunable = TRUE,
        description = "L2 regularization."
      ),
      max_cat_threshold = prop_integer(
        32L,
        min = 1L,
        tunable = TRUE,
        description = "Maximum number of split points for categorical features."
      ),
      min_data_per_group = prop_integer(
        32L,
        min = 1L,
        tunable = TRUE,
        description = "Minimum number of cases per categorical group."
      ),
      linear_tree = prop_boolean(
        FALSE,
        tunable = TRUE,
        description = "Fit linear models at leaves."
      ),
      ifw = prop_boolean(
        FALSE,
        tunable = TRUE,
        description = "Inverse frequency weighting of outcome classes."
      ),
      objective = prop_string(
        NULL,
        nullable = TRUE,
        default_on_null = TRUE,
        description = "LightGBM objective. Unset sets it from the outcome type."
      ),
      tree_learner = prop_string(
        "serial",
        enum = c("serial", "feature", "data", "voting"),
        description = "Tree learner type."
      ),
      force_col_wise = prop_boolean(
        TRUE,
        description = "Force column-wise histogram building (CPU only)."
      )
    ),
    lightgbm_objective_props(),
    lightgbm_regularization_props(),
    lightgbm_binning_props(),
    lightgbm_categorical_props(),
    lightgbm_determinism_props(),
    lightgbm_execution_props(),
    lightgbm_bagging_props(),
    lightgbm_feature_sampling_props(),
    lightgbm_cegb_props(),
    lightgbm_quantized_props(),
    lightgbm_constraint_props(),
    lightgbm_early_stopping_props()
  ),
  # Reads each property's `applies_when` spec, which is what gates the
  # objective-specific parameters on `objective`. Spec-driven, so it declares
  # no rule the schema does not already publish.
  validator = function(self) {
    check_applies_when(self)
  },
  reporting = list(
    primary = c(
      "nrounds",
      "num_leaves",
      "max_depth",
      "min_data_in_leaf",
      "feature_fraction",
      "bagging_fraction"
    )
  ),
  publication = SchemaPublication(
    role = "leaf",
    description = "LightGBM random forest.",
    order = 12L
  )
) # /rtemis::LightRFHyperparameters

# %% setup_LightRF ----
#' Setup LightRF Hyperparameters
#'
#' Setup hyperparameters for LightRF training.
#'
#' Get more information from [lightgbm::lgb.train].
#' `boosting`, `learning_rate`, `bagging_freq`, and `early_stopping_rounds`
#' are constants here: their values make `lightgbm` train a random forest.
#' All of them are settable in [setup_LightGBM].
#'
#' @param nrounds (Tunable) Integer [1, Inf): Number of boosting rounds.
#' @param num_leaves (Tunable) Integer [1, Inf): Maximum number of leaves in one tree.
#' @param max_depth (Tunable) Integer: Maximum depth of trees. -1 = no limit.
#' @param feature_fraction (Tunable) Optional Numeric (0, 1]: Fraction of features to use. NULL derives it from the data: sqrt(n_features)/n_features for classification, 0.33 for regression.
#' @param bagging_fraction (Tunable) Numeric (0, 1]: Fraction of cases sampled per tree.
#' @param lambda_l1 (Tunable) Numeric [0, Inf): L1 regularization.
#' @param lambda_l2 (Tunable) Numeric [0, Inf): L2 regularization.
#' @param max_cat_threshold (Tunable) Integer [1, Inf): Maximum number of categories for categorical features.
#' @param min_data_per_group (Tunable) Integer [1, Inf): Minimum number of observations per categorical group.
#' @param linear_tree (Tunable) Logical: If TRUE, use linear trees.
#' @param objective Optional Character: Objective function. NULL = set from outcome type.
#' @param early_stopping_min_delta (Tunable) Numeric [0, Inf): Smallest improvement that
#' resets the early-stopping counter.
#' @param deterministic Logical: Force reproducible results at some cost in speed.
#' @param objective_seed Integer: Random seed for the objective, where it draws.
#' @param force_row_wise Logical: Force row-wise histogram building. Cheaper in memory
#' than column-wise, slower per iteration.
#' @param histogram_pool_size Numeric: Memory cap in MB for the histogram cache; -1
#' leaves it uncapped.
#' @param top_k (Tunable) Optional Integer [1, Inf): Features each machine votes for in
#' the voting tree learner. Requires `tree_learner = "voting"`. NULL uses LightGBM's
#' default of 20.
#' @param pos_bagging_fraction (Tunable) Numeric (0, 1]: Fraction of positive cases
#' sampled per tree, for a binary outcome.
#' @param neg_bagging_fraction (Tunable) Numeric (0, 1]: Fraction of negative cases
#' sampled per tree, for a binary outcome.
#' @param bagging_seed Integer: Random seed for bagging.
#' @param feature_fraction_bynode (Tunable) Numeric (0, 1]: Fraction of features sampled
#' at each node, on top of the per-tree fraction.
#' @param feature_fraction_seed Integer: Random seed for feature sampling.
#' @param cegb_tradeoff (Tunable) Numeric [0, Inf): Overall multiplier on every
#' cost-efficiency penalty. Its scale is not comparable between boosting modes.
#' @param cegb_penalty_split (Tunable) Numeric [0, Inf): Cost charged per split, in units
#' of loss reduction.
#' @param cegb_penalty_feature_lazy Optional List: Per-feature cost charged the first
#' time a case uses it, in \[0, Inf). One vector applied to every tree, or one vector
#' per tree. NULL charges no cost.
#' @param cegb_penalty_feature_coupled Optional List: Per-feature cost charged the first
#' time any case uses it, in \[0, Inf). One vector applied to every tree, or one vector
#' per tree. NULL charges no cost.
#' @param use_quantized_grad Logical: Discretize gradients before finding splits. Faster,
#' and changes the fit.
#' @param num_grad_quant_bins (Tunable) Optional Integer [2, Inf): Bins the gradients are
#' discretized into. Requires `use_quantized_grad = TRUE`. NULL uses LightGBM's default of 4.
#' @param quant_train_renew_leaf Optional Logical: Recompute leaf values from the exact
#' gradients after each iteration. Requires `use_quantized_grad = TRUE`. NULL uses
#' LightGBM's default of FALSE.
#' @param stochastic_rounding Optional Logical: Round gradients stochastically rather than
#' to nearest. Requires `use_quantized_grad = TRUE`. NULL uses LightGBM's default of TRUE.
#' @param monotone_constraints Optional Integer \[-1, 1\] vector: Per-feature
#' monotonicity: 1 increasing, -1 decreasing, 0 unconstrained. One value per feature. NULL constrains no feature.
#' @param monotone_constraints_method Optional Character \{"basic", "intermediate",
#' "advanced"\}: How monotonicity is enforced. Requires `monotone_constraints`. NULL uses LightGBM's default, "basic".
#' @param monotone_penalty (Tunable) Optional Numeric [0, Inf): Depth penalty on splits
#' that would break monotonicity. Requires `monotone_constraints`. NULL uses LightGBM's
#' default of 0.
#' @param interaction_constraints Optional Character: Feature groups permitted to interact,
#' in LightGBM's own bracketed form, e.g. "\[0,1\],\[2,3\]". NULL permits every interaction.
#' @param feature_contri Optional Numeric vector: Per-feature multiplier on split gain,
#' one value per feature. NULL uses 1 for every feature.
#' @param min_data_in_leaf (Tunable) Integer [0, Inf): Minimum number of cases in a leaf.
#' @param min_sum_hessian_in_leaf (Tunable) Numeric [0, Inf): Minimum sum of hessians in a
#' leaf: the smooth counterpart of a case count.
#' @param min_gain_to_split (Tunable) Numeric [0, Inf): Minimum loss reduction a split must
#' produce for the split to be made.
#' @param max_delta_step (Tunable) Numeric: Cap on each leaf's output; 0 or less leaves it
#' uncapped.
#' @param path_smooth (Tunable) Numeric [0, Inf): Smooth each leaf towards its parent, more
#' strongly the fewer cases it holds.
#' @param extra_trees (Tunable) Logical: Choose one split threshold per feature at random
#' rather than the best.
#' @param extra_seed Integer: Random seed for the thresholds `extra_trees` draws.
#' @param linear_lambda (Tunable) Optional Numeric [0, Inf): L2 penalty on the linear models
#' fitted at the leaves. Requires `linear_tree = TRUE`. NULL uses LightGBM's default of 0.
#' @param max_bin (Tunable) Integer [2, Inf): Most bins a feature is discretized into. Fewer
#' is faster and more regularized.
#' @param min_data_in_bin (Tunable) Integer [1, Inf): Minimum number of cases per bin.
#' @param use_missing Logical: Handle missing values. FALSE ignores them.
#' @param zero_as_missing Logical: Treat zeros as missing, rather than only NA.
#' @param cat_l2 (Tunable) Numeric [0, Inf): L2 regularization on a categorical split.
#' @param cat_smooth (Tunable) Numeric [0, Inf): Smoothing over categorical levels, which
#' reduces the effect of rare ones.
#' @param max_cat_to_onehot (Tunable) Integer [1, Inf): Below this many levels, split
#' one-versus-rest rather than by partition.
#' @param alpha (Tunable) Optional Numeric (0, Inf): Huber delta or quantile level.
#' Requires `objective` to be "huber" or "quantile". NULL uses LightGBM's default of
#' 0.9.
#' @param tweedie_variance_power (Tunable) Optional Numeric [1, 2): Tweedie power: 1 is
#' Poisson-like, near 2 is gamma-like. Requires `objective = "tweedie"`. NULL uses
#' LightGBM's default of 1.5.
#' @param fair_c (Tunable) Optional Numeric (0, Inf): Fair loss scale. Requires
#' `objective = "fair"`. NULL uses LightGBM's default of 1.
#' @param poisson_max_delta_step (Tunable) Optional Numeric (0, Inf): Step cap
#' safeguarding Poisson optimization. Requires `objective = "poisson"`. NULL uses
#' LightGBM's default of 0.7.
#' @param sigmoid (Tunable) Optional Numeric (0, Inf): Sigmoid slope, for a binary or
#' one-vs-all objective. NULL uses LightGBM's default of 1.
#' @param boost_from_average Optional Logical: Start boosting from the constant score that
#' best fits the outcome under the objective, such as its mean for regression. NULL uses
#' LightGBM's default of TRUE.
#' @param reg_sqrt Optional Logical: Fit the square root of the outcome and square the
#' prediction back, for the "regression", "regression_l1", "fair", "quantile" or "mape"
#' objective. NULL uses LightGBM's default of FALSE.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#' @param device_type Optional Character: Deprecated and ignored. Set the compute device in the
#' `execution_config` passed to [train], e.g.
#' `setup_FutureExecution(device = "cuda")`; `"gpu"` is `device = "opencl"` there.
#' @param tree_learner Character \{"serial", "feature", "data", "voting"\}: Tree learner type.
#' @param force_col_wise Logical: Use only with CPU - If TRUE, force col-wise histogram building.
#'
#' @return LightRFHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' lightrf_hyperparams <- setup_LightRF(nrounds = 1000L, ifw = FALSE)
#' lightrf_hyperparams
setup_LightRF <- function(
  nrounds = 500L,
  num_leaves = 4096L,
  max_depth = -1L,
  feature_fraction = NULL,
  bagging_fraction = .623,
  lambda_l1 = 0,
  lambda_l2 = 0,
  max_cat_threshold = 32L,
  min_data_per_group = 32L,
  linear_tree = FALSE,
  ifw = FALSE,
  # fixed
  objective = NULL,
  early_stopping_min_delta = 0,
  deterministic = FALSE,
  objective_seed = 5L,
  force_row_wise = FALSE,
  histogram_pool_size = -1,
  top_k = NULL,
  pos_bagging_fraction = 1,
  neg_bagging_fraction = 1,
  bagging_seed = 3L,
  feature_fraction_bynode = 1,
  feature_fraction_seed = 2L,
  cegb_tradeoff = 1,
  cegb_penalty_split = 0,
  cegb_penalty_feature_lazy = NULL,
  cegb_penalty_feature_coupled = NULL,
  use_quantized_grad = FALSE,
  num_grad_quant_bins = NULL,
  quant_train_renew_leaf = NULL,
  stochastic_rounding = NULL,
  monotone_constraints = NULL,
  monotone_constraints_method = NULL,
  monotone_penalty = NULL,
  interaction_constraints = NULL,
  feature_contri = NULL,
  min_data_in_leaf = 20L,
  min_sum_hessian_in_leaf = 1e-3,
  min_gain_to_split = 0,
  max_delta_step = 0,
  path_smooth = 0,
  extra_trees = FALSE,
  extra_seed = 6L,
  linear_lambda = NULL,
  max_bin = 255L,
  min_data_in_bin = 3L,
  use_missing = TRUE,
  zero_as_missing = FALSE,
  cat_l2 = 10,
  cat_smooth = 10,
  max_cat_to_onehot = 4L,
  alpha = NULL,
  tweedie_variance_power = NULL,
  fair_c = NULL,
  poisson_max_delta_step = NULL,
  sigmoid = NULL,
  boost_from_average = NULL,
  reg_sqrt = NULL,
  device_type = NULL,
  tree_learner = "serial",
  force_col_wise = TRUE
) {
  apply_setup_defaults(LightRFHyperparameters)
  if (!is.null(device_type)) {
    .Deprecated(
      msg = paste0(
        "`setup_LightRF(device_type =)` is deprecated and ignored: set the compute device ",
        "in the `execution_config` passed to `train()`, e.g. ",
        "`setup_FutureExecution(device = \"cuda\")`."
      )
    )
  }
  nrounds <- clean_posint(nrounds)
  num_leaves <- clean_posint(num_leaves)
  max_depth <- clean_int(max_depth)
  max_cat_threshold <- clean_posint(max_cat_threshold)
  min_data_per_group <- clean_posint(min_data_per_group)
  LightRFHyperparameters(
    nrounds = nrounds,
    num_leaves = num_leaves,
    max_depth = max_depth,
    feature_fraction = feature_fraction,
    bagging_fraction = bagging_fraction,
    lambda_l1 = lambda_l1,
    lambda_l2 = lambda_l2,
    max_cat_threshold = max_cat_threshold,
    min_data_per_group = min_data_per_group,
    linear_tree = linear_tree,
    ifw = ifw,
    objective = objective,
    early_stopping_min_delta = early_stopping_min_delta,
    deterministic = deterministic,
    objective_seed = objective_seed,
    force_row_wise = force_row_wise,
    histogram_pool_size = histogram_pool_size,
    top_k = top_k,
    pos_bagging_fraction = pos_bagging_fraction,
    neg_bagging_fraction = neg_bagging_fraction,
    bagging_seed = bagging_seed,
    feature_fraction_bynode = feature_fraction_bynode,
    feature_fraction_seed = feature_fraction_seed,
    cegb_tradeoff = cegb_tradeoff,
    cegb_penalty_split = cegb_penalty_split,
    cegb_penalty_feature_lazy = cegb_penalty_feature_lazy,
    cegb_penalty_feature_coupled = cegb_penalty_feature_coupled,
    use_quantized_grad = use_quantized_grad,
    num_grad_quant_bins = num_grad_quant_bins,
    quant_train_renew_leaf = quant_train_renew_leaf,
    stochastic_rounding = stochastic_rounding,
    monotone_constraints = monotone_constraints,
    monotone_constraints_method = monotone_constraints_method,
    monotone_penalty = monotone_penalty,
    interaction_constraints = interaction_constraints,
    feature_contri = feature_contri,
    min_data_in_leaf = min_data_in_leaf,
    min_sum_hessian_in_leaf = min_sum_hessian_in_leaf,
    min_gain_to_split = min_gain_to_split,
    max_delta_step = max_delta_step,
    path_smooth = path_smooth,
    extra_trees = extra_trees,
    extra_seed = extra_seed,
    linear_lambda = linear_lambda,
    max_bin = max_bin,
    min_data_in_bin = min_data_in_bin,
    use_missing = use_missing,
    zero_as_missing = zero_as_missing,
    cat_l2 = cat_l2,
    cat_smooth = cat_smooth,
    max_cat_to_onehot = max_cat_to_onehot,
    alpha = alpha,
    tweedie_variance_power = tweedie_variance_power,
    fair_c = fair_c,
    poisson_max_delta_step = poisson_max_delta_step,
    sigmoid = sigmoid,
    boost_from_average = boost_from_average,
    reg_sqrt = reg_sqrt,
    tree_learner = tree_learner,
    force_col_wise = force_col_wise
  )
} # /rtemis::setup_LightRF


# %% LightGBMHyperparameters ----
#' @title LightGBMHyperparameters
#'
#' @description
#' Hyperparameters subclass for LightGBM. `nrounds` is derived (from
#' `force_nrounds`, or by early-stopping during tuning) and `best_iter` is
#' runtime state written by the Tuner.
#'
#' @author EDG
#' @keywords internal
#' @noRd
LightGBMHyperparameters <- schema_class(
  name = "LightGBMHyperparameters",
  parent = Hyperparameters,
  properties = c(
    list(
      algorithm = prop_algorithm("LightGBM"),
      max_nrounds = prop_integer(
        1000L,
        min = 1L,
        description = "Maximum number of boosting rounds when tuning nrounds by early stopping."
      ),
      force_nrounds = prop_integer(
        NULL,
        min = 1L,
        nullable = TRUE,
        description = "Train exactly this many boosting rounds, without early stopping; disables the search for nrounds. Unset selects nrounds during tuning, up to max_nrounds, from the best iteration on the validation cases of each tuning fit: where early stopping ends the fit, or, under dart boosting, which does not stop early, at the iteration that optimizes the validation metric."
      ),
      early_stopping_rounds = prop_integer(
        10L,
        min = 1L,
        description = "Number of rounds without improvement on the validation cases that stops a tuning fit selecting nrounds. A fit with nrounds set trains every round."
      ),
      num_leaves = prop_integer(
        8L,
        min = 1L,
        tunable = TRUE,
        description = "Maximum number of leaves in one tree."
      ),
      max_depth = prop_integer(
        -1L,
        tunable = TRUE,
        description = "Maximum tree depth. -1 = no limit."
      ),
      learning_rate = prop_float(
        0.01,
        exclusive_min = 0,
        max = 1,
        tunable = TRUE,
        description = "Learning rate."
      ),
      feature_fraction = prop_float(
        1.0,
        exclusive_min = 0,
        max = 1,
        tunable = TRUE,
        description = "Fraction of features sampled per tree."
      ),
      bagging_fraction = prop_float(
        1.0,
        exclusive_min = 0,
        max = 1,
        tunable = TRUE,
        description = "Fraction of cases sampled per tree (bagging fraction)."
      ),
      bagging_freq = prop_integer(
        1L,
        min = 1L,
        tunable = TRUE,
        description = "Bagging frequency."
      ),
      lambda_l1 = prop_float(
        0,
        min = 0,
        tunable = TRUE,
        description = "L1 regularization."
      ),
      lambda_l2 = prop_float(
        0,
        min = 0,
        tunable = TRUE,
        description = "L2 regularization."
      ),
      max_cat_threshold = prop_integer(
        32L,
        min = 1L,
        tunable = TRUE,
        description = "Maximum number of split points for categorical features."
      ),
      min_data_per_group = prop_integer(
        32L,
        min = 1L,
        tunable = TRUE,
        description = "Minimum number of cases per categorical group."
      ),
      linear_tree = prop_boolean(
        FALSE,
        tunable = TRUE,
        description = "Fit linear models at leaves."
      ),
      ifw = prop_boolean(
        FALSE,
        tunable = TRUE,
        description = "Inverse Frequency Weighting in classification."
      ),
      objective = prop_string(
        NULL,
        nullable = TRUE,
        default_on_null = TRUE,
        description = "LightGBM objective. Unset sets it from the outcome type."
      ),
      tree_learner = prop_string(
        "serial",
        enum = c("serial", "feature", "data", "voting"),
        description = "Tree learner type."
      ),
      force_col_wise = prop_boolean(
        TRUE,
        description = "Force column-wise histogram building (CPU only)."
      ),
      # Derived: force_nrounds if set, otherwise determined by early stopping
      # during tuning.
      nrounds = prop_state(prop_integer(
        NULL,
        min = 1L,
        nullable = TRUE,
        tune_on_null = TRUE,
        description = "Resolved number of boosting rounds. Unset lets early stopping determine it during tuning."
      )),
      # Run state: best iteration, written by the Tuner.
      best_iter = prop_state(prop_float(
        NULL,
        min = 0,
        nullable = TRUE,
        description = "Best iteration found by early stopping."
      ))
    ),
    lightgbm_objective_props(),
    lightgbm_boosting_props(),
    lightgbm_dart_props(),
    lightgbm_goss_props(),
    lightgbm_regularization_props(),
    lightgbm_binning_props(),
    lightgbm_categorical_props(),
    lightgbm_determinism_props(),
    lightgbm_execution_props(),
    lightgbm_bagging_props(),
    lightgbm_feature_sampling_props(),
    lightgbm_cegb_props(),
    lightgbm_quantized_props(),
    lightgbm_constraint_props(),
    lightgbm_early_stopping_props()
  ),
  validator = function(self) check_applies_when(self),
  rules = lightgbm_sampling_rules(),
  reporting = list(
    primary = c(
      "learning_rate",
      "num_leaves",
      "max_depth",
      "min_data_in_leaf",
      "feature_fraction",
      "bagging_fraction",
      "lambda_l1",
      "lambda_l2"
    )
  ),
  publication = SchemaPublication(
    role = "leaf",
    description = "LightGBM gradient boosting.",
    order = 13L
  )
) # /rtemis::LightGBMHyperparameters

method(update, LightGBMHyperparameters) <- function(
  object,
  hyperparameters,
  tuned = NULL,
  ...
) {
  object <- .update_hyperparameters(object, hyperparameters, tuned)
  # Update nrounds (e.g. in LightRuleFit)
  if (is.null(object@nrounds) && !is.null(object@force_nrounds)) {
    object@nrounds <- object@force_nrounds
  }
  object
} # /update.LightGBMHyperparameters


# %% setup_LightGBM ----
#' Setup LightGBM Hyperparameters
#'
#' Setup hyperparameters for LightGBM training.
#'
#' Get more information from [lightgbm::lgb.train].
#' `nrounds` is auto-tuned using early stopping (up to `max_nrounds`) unless
#' `force_nrounds` is set.
#'
#' @param max_nrounds Integer [1, Inf): Maximum number of boosting rounds.
#' @param force_nrounds Optional Integer [1, Inf): Train exactly this many boosting rounds, without early stopping, also when `dat_validation` is passed to [train()]. Disables search for nrounds. NULL selects `nrounds` during tuning, up to `max_nrounds`, from the `best_iter` of each tuning fit on its validation cases: where early stopping ends the fit, or, under "dart" boosting, which does not stop early, at the iteration that optimizes the validation metric.
#' @param early_stopping_rounds Integer [1, Inf): Number of rounds without improvement on the validation cases that stops a tuning fit selecting `nrounds`. A fit with `nrounds` set, from `force_nrounds` or from tuning, trains every round.
#' @param num_leaves (Tunable) Integer [1, Inf): Maximum number of leaves in one tree.
#' @param max_depth (Tunable) Integer: Maximum depth of trees. -1 = no limit.
#' @param learning_rate (Tunable) Numeric (0, 1]: Learning rate.
#' @param feature_fraction (Tunable) Numeric (0, 1]: Fraction of features to use.
#' @param bagging_fraction (Tunable) Numeric (0, 1]: Fraction of cases sampled per tree.
#' @param bagging_freq (Tunable) Integer [1, Inf): Resample every this many iterations.
#' @param lambda_l1 (Tunable) Numeric [0, Inf): L1 regularization.
#' @param lambda_l2 (Tunable) Numeric [0, Inf): L2 regularization.
#' @param max_cat_threshold (Tunable) Integer [1, Inf): Maximum number of categories for categorical features.
#' @param min_data_per_group (Tunable) Integer [1, Inf): Minimum number of observations per categorical group.
#' @param linear_tree (Tunable) Logical: If TRUE, use linear trees.
#' @param objective Optional Character: Objective function. NULL = set from outcome type.
#' @param early_stopping_min_delta (Tunable) Numeric [0, Inf): Smallest improvement that
#' resets the early-stopping counter.
#' @param deterministic Logical: Force reproducible results at some cost in speed.
#' @param objective_seed Integer: Random seed for the objective, where it draws.
#' @param force_row_wise Logical: Force row-wise histogram building. Cheaper in memory
#' than column-wise, slower per iteration.
#' @param histogram_pool_size Numeric: Memory cap in MB for the histogram cache; -1
#' leaves it uncapped.
#' @param top_k (Tunable) Optional Integer [1, Inf): Features each machine votes for in
#' the voting tree learner. Requires `tree_learner = "voting"`. NULL uses LightGBM's
#' default of 20.
#' @param pos_bagging_fraction (Tunable) Numeric (0, 1]: Fraction of positive cases
#' sampled per tree, for a binary outcome.
#' @param neg_bagging_fraction (Tunable) Numeric (0, 1]: Fraction of negative cases
#' sampled per tree, for a binary outcome.
#' @param bagging_seed Integer: Random seed for bagging.
#' @param feature_fraction_bynode (Tunable) Numeric (0, 1]: Fraction of features sampled
#' at each node, on top of the per-tree fraction.
#' @param feature_fraction_seed Integer: Random seed for feature sampling.
#' @param cegb_tradeoff (Tunable) Numeric [0, Inf): Overall multiplier on every
#' cost-efficiency penalty. Its scale is not comparable between boosting modes.
#' @param cegb_penalty_split (Tunable) Numeric [0, Inf): Cost charged per split, in units
#' of loss reduction.
#' @param cegb_penalty_feature_lazy Optional List: Per-feature cost charged the first
#' time a case uses it, in \[0, Inf). One vector applied to every tree, or one vector
#' per tree. NULL charges no cost.
#' @param cegb_penalty_feature_coupled Optional List: Per-feature cost charged the first
#' time any case uses it, in \[0, Inf). One vector applied to every tree, or one vector
#' per tree. NULL charges no cost.
#' @param use_quantized_grad Logical: Discretize gradients before finding splits. Faster,
#' and changes the fit.
#' @param num_grad_quant_bins (Tunable) Optional Integer [2, Inf): Bins the gradients are
#' discretized into. Requires `use_quantized_grad = TRUE`. NULL uses LightGBM's default of 4.
#' @param quant_train_renew_leaf Optional Logical: Recompute leaf values from the exact
#' gradients after each iteration. Requires `use_quantized_grad = TRUE`. NULL uses
#' LightGBM's default of FALSE.
#' @param stochastic_rounding Optional Logical: Round gradients stochastically rather than
#' to nearest. Requires `use_quantized_grad = TRUE`. NULL uses LightGBM's default of TRUE.
#' @param monotone_constraints Optional Integer \[-1, 1\] vector: Per-feature
#' monotonicity: 1 increasing, -1 decreasing, 0 unconstrained. One value per feature. NULL constrains no feature.
#' @param monotone_constraints_method Optional Character \{"basic", "intermediate",
#' "advanced"\}: How monotonicity is enforced. Requires `monotone_constraints`. NULL uses LightGBM's default, "basic".
#' @param monotone_penalty (Tunable) Optional Numeric [0, Inf): Depth penalty on splits
#' that would break monotonicity. Requires `monotone_constraints`. NULL uses LightGBM's
#' default of 0.
#' @param interaction_constraints Optional Character: Feature groups permitted to interact,
#' in LightGBM's own bracketed form, e.g. "\[0,1\],\[2,3\]". NULL permits every interaction.
#' @param feature_contri Optional Numeric vector: Per-feature multiplier on split gain,
#' one value per feature. NULL uses 1 for every feature.
#' @param min_data_in_leaf (Tunable) Integer [0, Inf): Minimum number of cases in a leaf.
#' @param min_sum_hessian_in_leaf (Tunable) Numeric [0, Inf): Minimum sum of hessians in a
#' leaf: the smooth counterpart of a case count.
#' @param min_gain_to_split (Tunable) Numeric [0, Inf): Minimum loss reduction a split must
#' produce for the split to be made.
#' @param max_delta_step (Tunable) Numeric: Cap on each leaf's output; 0 or less leaves it
#' uncapped.
#' @param path_smooth (Tunable) Numeric [0, Inf): Smooth each leaf towards its parent, more
#' strongly the fewer cases it holds.
#' @param extra_trees (Tunable) Logical: Choose one split threshold per feature at random
#' rather than the best.
#' @param extra_seed Integer: Random seed for the thresholds `extra_trees` draws.
#' @param linear_lambda (Tunable) Optional Numeric [0, Inf): L2 penalty on the linear models
#' fitted at the leaves. Requires `linear_tree = TRUE`. NULL uses LightGBM's default of 0.
#' @param max_bin (Tunable) Integer [2, Inf): Most bins a feature is discretized into. Fewer
#' is faster and more regularized.
#' @param min_data_in_bin (Tunable) Integer [1, Inf): Minimum number of cases per bin.
#' @param use_missing Logical: Handle missing values. FALSE ignores them.
#' @param zero_as_missing Logical: Treat zeros as missing, rather than only NA.
#' @param cat_l2 (Tunable) Numeric [0, Inf): L2 regularization on a categorical split.
#' @param cat_smooth (Tunable) Numeric [0, Inf): Smoothing over categorical levels, which
#' reduces the effect of rare ones.
#' @param max_cat_to_onehot (Tunable) Integer [1, Inf): Below this many levels, split
#' one-versus-rest rather than by partition.
#' @param boosting Character \{"gbdt", "rf", "dart"\}: Boosting algorithm:
#' gradient boosting, random forest, or DART (dropout).
#' @param data_sample_strategy Character \{"bagging", "goss"\}: How cases are
#' subsampled: at random, or by gradient magnitude (GOSS). GOSS cannot be combined
#' with bagging, so it requires `bagging_fraction = 1`.
#' @param drop_rate (Tunable) Optional Numeric \[0, 1\]: Fraction of existing trees
#' to drop per iteration. Requires `boosting = "dart"`. NULL uses LightGBM's
#' default of 0.1.
#' @param max_drop (Tunable) Optional Integer: Most trees dropped in one iteration;
#' 0 or less removes the cap. Requires `boosting = "dart"`. NULL uses LightGBM's
#' default of 50.
#' @param skip_drop (Tunable) Optional Numeric \[0, 1\]: Probability of skipping
#' dropout for an iteration. Requires `boosting = "dart"`. NULL uses LightGBM's
#' default of 0.5.
#' @param uniform_drop (Tunable) Optional Logical: Drop trees uniformly rather than
#' weighted. Requires `boosting = "dart"`. NULL uses LightGBM's default of FALSE.
#' @param xgboost_dart_mode (Tunable) Optional Logical: Use the XGBoost DART
#' normalization. Requires `boosting = "dart"`. NULL uses LightGBM's default of
#' FALSE.
#' @param drop_seed Optional Integer: Random seed for choosing which trees to drop.
#' Requires `boosting = "dart"`. NULL uses LightGBM's default of 4.
#' @param top_rate (Tunable) Optional Numeric \[0, 1\]: Share of large-gradient cases
#' GOSS retains. Requires `data_sample_strategy = "goss"`. NULL uses LightGBM's
#' default of 0.2.
#' @param other_rate (Tunable) Optional Numeric \[0, 1\]: Share of the remaining cases
#' GOSS retains; with `top_rate` it must not exceed 1. Requires
#' `data_sample_strategy = "goss"`. NULL uses LightGBM's default of 0.1.
#' @param alpha (Tunable) Optional Numeric (0, Inf): Huber delta or quantile level.
#' Requires `objective` to be "huber" or "quantile". NULL uses LightGBM's default of
#' 0.9.
#' @param tweedie_variance_power (Tunable) Optional Numeric [1, 2): Tweedie power: 1 is
#' Poisson-like, near 2 is gamma-like. Requires `objective = "tweedie"`. NULL uses
#' LightGBM's default of 1.5.
#' @param fair_c (Tunable) Optional Numeric (0, Inf): Fair loss scale. Requires
#' `objective = "fair"`. NULL uses LightGBM's default of 1.
#' @param poisson_max_delta_step (Tunable) Optional Numeric (0, Inf): Step cap
#' safeguarding Poisson optimization. Requires `objective = "poisson"`. NULL uses
#' LightGBM's default of 0.7.
#' @param sigmoid (Tunable) Optional Numeric (0, Inf): Sigmoid slope, for a binary or
#' one-vs-all objective. NULL uses LightGBM's default of 1.
#' @param boost_from_average Optional Logical: Start boosting from the constant score that
#' best fits the outcome under the objective, such as its mean for regression. NULL uses
#' LightGBM's default of TRUE.
#' @param reg_sqrt Optional Logical: Fit the square root of the outcome and square the
#' prediction back, for the "regression", "regression_l1", "fair", "quantile" or "mape"
#' objective. NULL uses LightGBM's default of FALSE.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#' @param device_type Optional Character: Deprecated and ignored. Set the compute device in the
#' `execution_config` passed to [train], e.g.
#' `setup_FutureExecution(device = "cuda")`; `"gpu"` is `device = "opencl"` there.
#' @param tree_learner Character \{"serial", "feature", "data", "voting"\}: Tree learner type.
#' @param force_col_wise Logical: Use only with CPU - If TRUE, force col-wise histogram building.
#'
#' @return LightGBMHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' lightgbm_hyperparams <- setup_LightGBM(
#'   max_nrounds = 500L,
#'   learning_rate = tune_over(0.001, 0.01, 0.05), ifw = TRUE
#' )
#' lightgbm_hyperparams
setup_LightGBM <- function(
  max_nrounds = 1000L,
  force_nrounds = NULL,
  early_stopping_rounds = 10L,
  # tunable
  num_leaves = 8L,
  max_depth = -1L,
  learning_rate = 0.01,
  feature_fraction = 1.0,
  bagging_fraction = 1.0,
  bagging_freq = 1L,
  lambda_l1 = 0,
  lambda_l2 = 0,
  max_cat_threshold = 32L,
  min_data_per_group = 32L,
  linear_tree = FALSE,
  ifw = FALSE,
  objective = NULL,
  early_stopping_min_delta = 0,
  deterministic = FALSE,
  objective_seed = 5L,
  force_row_wise = FALSE,
  histogram_pool_size = -1,
  top_k = NULL,
  pos_bagging_fraction = 1,
  neg_bagging_fraction = 1,
  bagging_seed = 3L,
  feature_fraction_bynode = 1,
  feature_fraction_seed = 2L,
  cegb_tradeoff = 1,
  cegb_penalty_split = 0,
  cegb_penalty_feature_lazy = NULL,
  cegb_penalty_feature_coupled = NULL,
  use_quantized_grad = FALSE,
  num_grad_quant_bins = NULL,
  quant_train_renew_leaf = NULL,
  stochastic_rounding = NULL,
  monotone_constraints = NULL,
  monotone_constraints_method = NULL,
  monotone_penalty = NULL,
  interaction_constraints = NULL,
  feature_contri = NULL,
  min_data_in_leaf = 20L,
  min_sum_hessian_in_leaf = 1e-3,
  min_gain_to_split = 0,
  max_delta_step = 0,
  path_smooth = 0,
  extra_trees = FALSE,
  extra_seed = 6L,
  linear_lambda = NULL,
  max_bin = 255L,
  min_data_in_bin = 3L,
  use_missing = TRUE,
  zero_as_missing = FALSE,
  cat_l2 = 10,
  cat_smooth = 10,
  max_cat_to_onehot = 4L,
  boosting = "gbdt",
  data_sample_strategy = "bagging",
  drop_rate = NULL,
  max_drop = NULL,
  skip_drop = NULL,
  uniform_drop = NULL,
  xgboost_dart_mode = NULL,
  drop_seed = NULL,
  top_rate = NULL,
  other_rate = NULL,
  alpha = NULL,
  tweedie_variance_power = NULL,
  fair_c = NULL,
  poisson_max_delta_step = NULL,
  sigmoid = NULL,
  boost_from_average = NULL,
  reg_sqrt = NULL,
  device_type = NULL,
  tree_learner = "serial",
  force_col_wise = TRUE
) {
  apply_setup_defaults(LightGBMHyperparameters)
  if (!is.null(device_type)) {
    .Deprecated(
      msg = paste0(
        "`setup_LightGBM(device_type =)` is deprecated and ignored: set the compute device ",
        "in the `execution_config` passed to `train()`, e.g. ",
        "`setup_FutureExecution(device = \"cuda\")`."
      )
    )
  }
  max_nrounds <- clean_posint(max_nrounds)
  force_nrounds <- clean_posint(force_nrounds)
  early_stopping_rounds <- clean_posint(early_stopping_rounds)
  num_leaves <- clean_posint(num_leaves)
  max_depth <- clean_int(max_depth)
  bagging_freq <- clean_posint(bagging_freq)
  max_cat_threshold <- clean_posint(max_cat_threshold)
  min_data_per_group <- clean_posint(min_data_per_group)
  LightGBMHyperparameters(
    max_nrounds = max_nrounds,
    force_nrounds = force_nrounds,
    early_stopping_rounds = early_stopping_rounds,
    num_leaves = num_leaves,
    max_depth = max_depth,
    learning_rate = learning_rate,
    feature_fraction = feature_fraction,
    bagging_fraction = bagging_fraction,
    bagging_freq = bagging_freq,
    lambda_l1 = lambda_l1,
    lambda_l2 = lambda_l2,
    max_cat_threshold = max_cat_threshold,
    min_data_per_group = min_data_per_group,
    linear_tree = linear_tree,
    ifw = ifw,
    objective = objective,
    early_stopping_min_delta = early_stopping_min_delta,
    deterministic = deterministic,
    objective_seed = objective_seed,
    force_row_wise = force_row_wise,
    histogram_pool_size = histogram_pool_size,
    top_k = top_k,
    pos_bagging_fraction = pos_bagging_fraction,
    neg_bagging_fraction = neg_bagging_fraction,
    bagging_seed = bagging_seed,
    feature_fraction_bynode = feature_fraction_bynode,
    feature_fraction_seed = feature_fraction_seed,
    cegb_tradeoff = cegb_tradeoff,
    cegb_penalty_split = cegb_penalty_split,
    cegb_penalty_feature_lazy = cegb_penalty_feature_lazy,
    cegb_penalty_feature_coupled = cegb_penalty_feature_coupled,
    use_quantized_grad = use_quantized_grad,
    num_grad_quant_bins = num_grad_quant_bins,
    quant_train_renew_leaf = quant_train_renew_leaf,
    stochastic_rounding = stochastic_rounding,
    monotone_constraints = monotone_constraints,
    monotone_constraints_method = monotone_constraints_method,
    monotone_penalty = monotone_penalty,
    interaction_constraints = interaction_constraints,
    feature_contri = feature_contri,
    min_data_in_leaf = min_data_in_leaf,
    min_sum_hessian_in_leaf = min_sum_hessian_in_leaf,
    min_gain_to_split = min_gain_to_split,
    max_delta_step = max_delta_step,
    path_smooth = path_smooth,
    extra_trees = extra_trees,
    extra_seed = extra_seed,
    linear_lambda = linear_lambda,
    max_bin = max_bin,
    min_data_in_bin = min_data_in_bin,
    use_missing = use_missing,
    zero_as_missing = zero_as_missing,
    cat_l2 = cat_l2,
    cat_smooth = cat_smooth,
    max_cat_to_onehot = max_cat_to_onehot,
    boosting = boosting,
    data_sample_strategy = data_sample_strategy,
    drop_rate = drop_rate,
    max_drop = max_drop,
    skip_drop = skip_drop,
    uniform_drop = uniform_drop,
    xgboost_dart_mode = xgboost_dart_mode,
    drop_seed = drop_seed,
    top_rate = top_rate,
    other_rate = other_rate,
    alpha = alpha,
    tweedie_variance_power = tweedie_variance_power,
    fair_c = fair_c,
    poisson_max_delta_step = poisson_max_delta_step,
    sigmoid = sigmoid,
    boost_from_average = boost_from_average,
    reg_sqrt = reg_sqrt,
    tree_learner = tree_learner,
    force_col_wise = force_col_wise,
    nrounds = force_nrounds
  )
} # /rtemis::setup_LightGBM


# %% LightRuleFitHyperparameters ----
# Which of LightRuleFit's hyperparameters go to which step. `@alpha` and
# `@lambda` are the GLMNET step's; everything else the class shares with
# `LightGBMHyperparameters` goes to the LightGBM step.
LightRuleFit_glmnet_params <- c("alpha_glmnet", "lambda_glmnet")


# %% LightRuleFit_lightgbm_params ----
#' Hyperparameters forwarded to LightRuleFit's LightGBM step
#'
#' Derived from the two class declarations: every property LightRuleFit shares
#' with `LightGBMHyperparameters`, less the two that belong to the GLMNET step
#' and the `ifw` switches, which `train_LightRuleFit()` resolves per step. A
#' property added to both classes is forwarded without further change.
#'
#' @return Character vector of hyperparameter names.
#'
#' @author EDG
#' @keywords internal
#' @noRd
LightRuleFit_lightgbm_params <- function() {
  shared <- intersect(
    hp_prop_names(LightRuleFitHyperparameters),
    hp_prop_names(LightGBMHyperparameters)
  )
  setdiff(
    shared,
    c(LightRuleFit_glmnet_params, "ifw", "ifw_lightgbm", "ifw_glmnet")
  )
} # /rtemis::LightRuleFit_lightgbm_params

#' @title LightRuleFitHyperparameters
#'
#' @description
#' Hyperparameters subclass for LightRuleFit. The class validator enforces
#' that `ifw` (which applies to both steps) is not combined with the
#' per-step `ifw_lightgbm` / `ifw_glmnet`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
LightRuleFitHyperparameters <- schema_class(
  name = "LightRuleFitHyperparameters",
  parent = Hyperparameters,
  properties = c(
    list(
      algorithm = prop_algorithm("LightRuleFit"),
      force_col_wise = prop_boolean(
        TRUE,
        description = "Force column-wise histogram building (CPU only)."
      ),
      tree_learner = prop_string(
        "serial",
        enum = c("serial", "feature", "data", "voting"),
        description = "Tree learner type."
      ),
      feature_fraction = prop_float(
        1.0,
        exclusive_min = 0,
        max = 1,
        tunable = TRUE,
        description = "Fraction of features sampled per tree."
      ),
      linear_tree = prop_boolean(
        FALSE,
        tunable = TRUE,
        description = "Fit linear models at leaves."
      ),
      max_cat_threshold = prop_integer(
        32L,
        min = 1L,
        tunable = TRUE,
        description = "Maximum number of split points for categorical features."
      ),
      min_data_per_group = prop_integer(
        32L,
        min = 1L,
        tunable = TRUE,
        description = "Minimum number of cases per categorical group."
      ),
      nrounds = prop_integer(
        200L,
        min = 1L,
        tunable = TRUE,
        description = "Number of boosting rounds (LightGBM step)."
      ),
      num_leaves = prop_integer(
        32L,
        min = 1L,
        tunable = TRUE,
        description = "Maximum number of leaves in one tree (LightGBM step)."
      ),
      max_depth = prop_integer(
        4L,
        tunable = TRUE,
        description = "Maximum tree depth (LightGBM step). -1 = no limit."
      ),
      learning_rate = prop_float(
        0.1,
        exclusive_min = 0,
        max = 1,
        tunable = TRUE,
        description = "Learning rate (LightGBM step)."
      ),
      bagging_fraction = prop_float(
        0.666,
        exclusive_min = 0,
        max = 1,
        tunable = TRUE,
        description = "Fraction of cases sampled per tree (LightGBM step)."
      ),
      bagging_freq = prop_integer(
        1L,
        min = 1L,
        tunable = TRUE,
        description = "Bagging frequency (LightGBM step)."
      ),
      lambda_l1 = prop_float(
        0,
        min = 0,
        tunable = TRUE,
        description = "L1 regularization (LightGBM step)."
      ),
      lambda_l2 = prop_float(
        0,
        min = 0,
        tunable = TRUE,
        description = "L2 regularization (LightGBM step)."
      ),
      objective = prop_string(
        NULL,
        nullable = TRUE,
        default_on_null = TRUE,
        description = "LightGBM objective. Unset sets it from the outcome type."
      ),
      ifw_lightgbm = prop_boolean(
        FALSE,
        tunable = TRUE,
        description = "Inverse Frequency Weighting in the LightGBM step."
      ),
      alpha_glmnet = prop_float(
        1,
        min = 0,
        max = 1,
        tunable = TRUE,
        description = "Elastic net mixing parameter (GLMNET step)."
      ),
      lambda_glmnet = prop_float(
        NULL,
        min = 0,
        nullable = TRUE,
        tunable = TRUE,
        description = "Regularization strength (GLMNET step). Unset lets the backend's internal cross-validation determine it."
      ),
      ifw_glmnet = prop_boolean(
        FALSE,
        tunable = TRUE,
        description = "Inverse Frequency Weighting in the GLMNET step."
      ),
      ifw = prop_boolean(
        FALSE,
        description = "Inverse Frequency Weighting in both steps. Cannot be combined with ifw_lightgbm or ifw_glmnet."
      )
    ),
    lightgbm_objective_props(),
    lightgbm_boosting_props(),
    lightgbm_dart_props(),
    lightgbm_goss_props(),
    lightgbm_regularization_props(),
    lightgbm_binning_props(),
    lightgbm_categorical_props(),
    lightgbm_determinism_props(),
    lightgbm_execution_props(),
    lightgbm_bagging_props(),
    lightgbm_feature_sampling_props(),
    lightgbm_cegb_props(),
    lightgbm_quantized_props(),
    lightgbm_constraint_props()
  ),
  validator = function(self) check_applies_when(self),
  rules = c(
    lightgbm_sampling_rules(),
    list(
      ForbidTogether(
        id = "lightrulefit.ifw-lightgbm",
        message = "ifw cannot be combined with ifw_lightgbm.",
        conditions = list(
          SchemaPredicate(property = "ifw", equals = TRUE),
          SchemaPredicate(property = "ifw_lightgbm", equals = TRUE)
        )
      ),
      ForbidTogether(
        id = "lightrulefit.ifw-glmnet",
        message = "ifw cannot be combined with ifw_glmnet.",
        conditions = list(
          SchemaPredicate(property = "ifw", equals = TRUE),
          SchemaPredicate(property = "ifw_glmnet", equals = TRUE)
        )
      )
    )
  ),
  reporting = list(
    primary = c(
      "nrounds",
      "num_leaves",
      "max_depth",
      "learning_rate",
      "alpha_glmnet",
      "lambda_glmnet"
    )
  ),
  publication = SchemaPublication(
    role = "leaf",
    description = "LightRuleFit (LightGBM rules + GLMNET).",
    order = 14L
  )
) # /rtemis::LightRuleFitHyperparameters


# %% setup_LightRuleFit ----
#' Setup LightRuleFit Hyperparameters
#'
#' Setup hyperparameters for LightRuleFit training.
#'
#' Get more information from [lightgbm::lgb.train].
#'
#' @param nrounds (Tunable) Integer [1, Inf): Number of boosting rounds.
#' @param num_leaves (Tunable) Integer [1, Inf): Maximum number of leaves in one tree.
#' @param max_depth (Tunable) Integer: Maximum depth of trees.
#' @param learning_rate (Tunable) Numeric (0, 1]: Learning rate.
#' @param bagging_fraction (Tunable) Numeric (0, 1]: Fraction of cases sampled per tree.
#' @param bagging_freq (Tunable) Integer [1, Inf): Resample every this many iterations.
#' @param lambda_l1 (Tunable) Numeric [0, Inf): L1 regularization.
#' @param lambda_l2 (Tunable) Numeric [0, Inf): L2 regularization.
#' @param objective Optional Character: Objective function. NULL = set from outcome type.
#' @param force_col_wise Logical: Force column-wise histogram building (CPU only).
#' @param tree_learner Character \{"serial", "feature", "data", "voting"\}: Tree learner
#' type.
#' @param top_k (Tunable) Optional Integer [1, Inf): Features each machine votes for in
#' the voting tree learner. Requires `tree_learner = "voting"`. NULL uses LightGBM's
#' default of 20.
#' @param feature_fraction (Tunable) Numeric (0, 1]: Fraction of features sampled per tree.
#' @param feature_fraction_bynode (Tunable) Numeric (0, 1]: Fraction of features sampled
#' at each node, on top of the per-tree fraction.
#' @param feature_fraction_seed Integer: Random seed for feature sampling.
#' @param linear_tree (Tunable) Logical: Fit linear models at leaves.
#' @param linear_lambda (Tunable) Optional Numeric [0, Inf): L2 penalty on the linear models
#' fitted at the leaves. Requires `linear_tree = TRUE`. NULL uses LightGBM's default of 0.
#' @param max_cat_threshold (Tunable) Integer [1, Inf): Maximum number of split points for
#' categorical features.
#' @param min_data_per_group (Tunable) Integer [1, Inf): Minimum number of cases per
#' categorical group.
#' @param alpha (Tunable) Optional Numeric (0, Inf): Huber delta or quantile level.
#' Requires `objective` to be "huber" or "quantile". NULL uses LightGBM's default of 0.9.
#' @param deterministic Logical: Force reproducible results at some cost in speed.
#' @param objective_seed Integer: Random seed for the objective, where it draws.
#' @param force_row_wise Logical: Force row-wise histogram building. Cheaper in memory
#' than column-wise, slower per iteration.
#' @param histogram_pool_size Numeric: Memory cap in MB for the histogram cache; -1
#' leaves it uncapped.
#' @param pos_bagging_fraction (Tunable) Numeric (0, 1]: Fraction of positive cases
#' sampled per tree, for a binary outcome.
#' @param neg_bagging_fraction (Tunable) Numeric (0, 1]: Fraction of negative cases
#' sampled per tree, for a binary outcome.
#' @param bagging_seed Integer: Random seed for bagging.
#' @param cegb_tradeoff (Tunable) Numeric [0, Inf): Overall multiplier on every
#' cost-efficiency penalty. Its scale is not comparable between boosting modes.
#' @param cegb_penalty_split (Tunable) Numeric [0, Inf): Cost charged per split, in units
#' of loss reduction.
#' @param cegb_penalty_feature_lazy Optional List: Per-feature cost charged the first
#' time a case uses it, in \[0, Inf). One vector applied to every tree, or one vector
#' per tree. NULL charges no cost.
#' @param cegb_penalty_feature_coupled Optional List: Per-feature cost charged the first
#' time any case uses it, in \[0, Inf). One vector applied to every tree, or one vector
#' per tree. NULL charges no cost.
#' @param use_quantized_grad Logical: Discretize gradients before finding splits. Faster,
#' and changes the fit.
#' @param num_grad_quant_bins (Tunable) Optional Integer [2, Inf): Bins the gradients are
#' discretized into. Requires `use_quantized_grad = TRUE`. NULL uses LightGBM's default of 4.
#' @param quant_train_renew_leaf Optional Logical: Recompute leaf values from the exact
#' gradients after each iteration. Requires `use_quantized_grad = TRUE`. NULL uses
#' LightGBM's default of FALSE.
#' @param stochastic_rounding Optional Logical: Round gradients stochastically rather than
#' to nearest. Requires `use_quantized_grad = TRUE`. NULL uses LightGBM's default of TRUE.
#' @param monotone_constraints Optional Integer \[-1, 1\] vector: Per-feature
#' monotonicity: 1 increasing, -1 decreasing, 0 unconstrained. One value per feature. NULL constrains no feature.
#' @param monotone_constraints_method Optional Character \{"basic", "intermediate",
#' "advanced"\}: How monotonicity is enforced. Requires `monotone_constraints`. NULL uses LightGBM's default, "basic".
#' @param monotone_penalty (Tunable) Optional Numeric [0, Inf): Depth penalty on splits
#' that would break monotonicity. Requires `monotone_constraints`. NULL uses LightGBM's
#' default of 0.
#' @param interaction_constraints Optional Character: Feature groups permitted to interact,
#' in LightGBM's own bracketed form, e.g. "\[0,1\],\[2,3\]". NULL permits every interaction.
#' @param feature_contri Optional Numeric vector: Per-feature multiplier on split gain,
#' one value per feature. NULL uses 1 for every feature.
#' @param min_data_in_leaf (Tunable) Integer [0, Inf): Minimum number of cases in a leaf.
#' @param min_sum_hessian_in_leaf (Tunable) Numeric [0, Inf): Minimum sum of hessians in a
#' leaf: the smooth counterpart of a case count.
#' @param min_gain_to_split (Tunable) Numeric [0, Inf): Minimum loss reduction a split must
#' produce for the split to be made.
#' @param max_delta_step (Tunable) Numeric: Cap on each leaf's output; 0 or less leaves it
#' uncapped.
#' @param path_smooth (Tunable) Numeric [0, Inf): Smooth each leaf towards its parent, more
#' strongly the fewer cases it holds.
#' @param extra_trees (Tunable) Logical: Choose one split threshold per feature at random
#' rather than the best.
#' @param extra_seed Integer: Random seed for the thresholds `extra_trees` draws.
#' @param max_bin (Tunable) Integer [2, Inf): Most bins a feature is discretized into. Fewer
#' is faster and more regularized.
#' @param min_data_in_bin (Tunable) Integer [1, Inf): Minimum number of cases per bin.
#' @param use_missing Logical: Handle missing values. FALSE ignores them.
#' @param zero_as_missing Logical: Treat zeros as missing, rather than only NA.
#' @param cat_l2 (Tunable) Numeric [0, Inf): L2 regularization on a categorical split.
#' @param cat_smooth (Tunable) Numeric [0, Inf): Smoothing over categorical levels, which
#' reduces the effect of rare ones.
#' @param max_cat_to_onehot (Tunable) Integer [1, Inf): Below this many levels, split
#' one-versus-rest rather than by partition.
#' @param boosting Character \{"gbdt", "rf", "dart"\}: Boosting algorithm:
#' gradient boosting, random forest, or DART (dropout).
#' @param data_sample_strategy Character \{"bagging", "goss"\}: How cases are
#' subsampled: at random, or by gradient magnitude (GOSS). GOSS cannot be combined
#' with bagging, so it requires `bagging_fraction = 1`.
#' @param drop_rate (Tunable) Optional Numeric \[0, 1\]: Fraction of existing trees
#' to drop per iteration. Requires `boosting = "dart"`. NULL uses LightGBM's
#' default of 0.1.
#' @param max_drop (Tunable) Optional Integer: Most trees dropped in one iteration;
#' 0 or less removes the cap. Requires `boosting = "dart"`. NULL uses LightGBM's
#' default of 50.
#' @param skip_drop (Tunable) Optional Numeric \[0, 1\]: Probability of skipping
#' dropout for an iteration. Requires `boosting = "dart"`. NULL uses LightGBM's
#' default of 0.5.
#' @param uniform_drop (Tunable) Optional Logical: Drop trees uniformly rather than
#' weighted. Requires `boosting = "dart"`. NULL uses LightGBM's default of FALSE.
#' @param xgboost_dart_mode (Tunable) Optional Logical: Use the XGBoost DART
#' normalization. Requires `boosting = "dart"`. NULL uses LightGBM's default of
#' FALSE.
#' @param drop_seed Optional Integer: Random seed for choosing which trees to drop.
#' Requires `boosting = "dart"`. NULL uses LightGBM's default of 4.
#' @param top_rate (Tunable) Optional Numeric \[0, 1\]: Share of large-gradient cases
#' GOSS retains. Requires `data_sample_strategy = "goss"`. NULL uses LightGBM's
#' default of 0.2.
#' @param other_rate (Tunable) Optional Numeric \[0, 1\]: Share of the remaining cases
#' GOSS retains; with `top_rate` it must not exceed 1. Requires
#' `data_sample_strategy = "goss"`. NULL uses LightGBM's default of 0.1.
#' @param tweedie_variance_power (Tunable) Optional Numeric [1, 2): Tweedie power: 1 is
#' Poisson-like, near 2 is gamma-like. Requires `objective = "tweedie"`. NULL uses
#' LightGBM's default of 1.5.
#' @param fair_c (Tunable) Optional Numeric (0, Inf): Fair loss scale. Requires
#' `objective = "fair"`. NULL uses LightGBM's default of 1.
#' @param poisson_max_delta_step (Tunable) Optional Numeric (0, Inf): Step cap
#' safeguarding Poisson optimization. Requires `objective = "poisson"`. NULL uses
#' LightGBM's default of 0.7.
#' @param sigmoid (Tunable) Optional Numeric (0, Inf): Sigmoid slope, for a binary or
#' one-vs-all objective. NULL uses LightGBM's default of 1.
#' @param boost_from_average Optional Logical: Start boosting from the constant score that
#' best fits the outcome under the objective, such as its mean for regression. NULL uses
#' LightGBM's default of TRUE.
#' @param reg_sqrt Optional Logical: Fit the square root of the outcome and square the
#' prediction back, for the "regression", "regression_l1", "fair", "quantile" or "mape"
#' objective. NULL uses LightGBM's default of FALSE.
#' @param ifw_lightgbm (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in the LightGBM
#' step.
#' @param alpha_glmnet (Tunable) Numeric \[0, 1\]: Alpha for GLMNET.
#' @param lambda_glmnet (Tunable) Optional Numeric [0, Inf): Lambda for GLMNET. NULL = determined by cv.glmnet.
#' @param ifw_glmnet (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in the GLMNET step.
#' @param ifw Logical: If TRUE, use Inverse Frequency Weighting in classification. This applies IFW
#' to both LightGBM and GLMNET; cannot be combined with `ifw_lightgbm` or `ifw_glmnet`.
#'
#' @return LightRuleFitHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' lightrulefit_hyperparams <- setup_LightRuleFit(nrounds = 300L, max_depth = 3L)
#' lightrulefit_hyperparams
setup_LightRuleFit <- function(
  nrounds = 200L,
  num_leaves = 32L,
  max_depth = 4L,
  learning_rate = 0.1,
  bagging_fraction = 0.666,
  bagging_freq = 1L,
  lambda_l1 = 0,
  lambda_l2 = 0,
  objective = NULL,
  force_col_wise = TRUE,
  tree_learner = "serial",
  top_k = NULL,
  feature_fraction = 1.0,
  feature_fraction_bynode = 1,
  feature_fraction_seed = 2L,
  linear_tree = FALSE,
  linear_lambda = NULL,
  max_cat_threshold = 32L,
  min_data_per_group = 32L,
  alpha = NULL,
  deterministic = FALSE,
  objective_seed = 5L,
  force_row_wise = FALSE,
  histogram_pool_size = -1,
  pos_bagging_fraction = 1,
  neg_bagging_fraction = 1,
  bagging_seed = 3L,
  cegb_tradeoff = 1,
  cegb_penalty_split = 0,
  cegb_penalty_feature_lazy = NULL,
  cegb_penalty_feature_coupled = NULL,
  use_quantized_grad = FALSE,
  num_grad_quant_bins = NULL,
  quant_train_renew_leaf = NULL,
  stochastic_rounding = NULL,
  monotone_constraints = NULL,
  monotone_constraints_method = NULL,
  monotone_penalty = NULL,
  interaction_constraints = NULL,
  feature_contri = NULL,
  min_data_in_leaf = 20L,
  min_sum_hessian_in_leaf = 1e-3,
  min_gain_to_split = 0,
  max_delta_step = 0,
  path_smooth = 0,
  extra_trees = FALSE,
  extra_seed = 6L,
  max_bin = 255L,
  min_data_in_bin = 3L,
  use_missing = TRUE,
  zero_as_missing = FALSE,
  cat_l2 = 10,
  cat_smooth = 10,
  max_cat_to_onehot = 4L,
  boosting = "gbdt",
  data_sample_strategy = "bagging",
  drop_rate = NULL,
  max_drop = NULL,
  skip_drop = NULL,
  uniform_drop = NULL,
  xgboost_dart_mode = NULL,
  drop_seed = NULL,
  top_rate = NULL,
  other_rate = NULL,
  tweedie_variance_power = NULL,
  fair_c = NULL,
  poisson_max_delta_step = NULL,
  sigmoid = NULL,
  boost_from_average = NULL,
  reg_sqrt = NULL,
  ifw_lightgbm = FALSE,
  alpha_glmnet = 1,
  lambda_glmnet = NULL,
  ifw_glmnet = FALSE,
  ifw = FALSE
) {
  apply_setup_defaults(LightRuleFitHyperparameters)
  nrounds <- clean_posint(nrounds)
  num_leaves <- clean_posint(num_leaves)
  max_depth <- clean_int(max_depth)
  bagging_freq <- clean_posint(bagging_freq)
  LightRuleFitHyperparameters(
    nrounds = nrounds,
    num_leaves = num_leaves,
    max_depth = max_depth,
    learning_rate = learning_rate,
    bagging_fraction = bagging_fraction,
    bagging_freq = bagging_freq,
    lambda_l1 = lambda_l1,
    lambda_l2 = lambda_l2,
    objective = objective,
    force_col_wise = force_col_wise,
    tree_learner = tree_learner,
    top_k = top_k,
    feature_fraction = feature_fraction,
    feature_fraction_bynode = feature_fraction_bynode,
    feature_fraction_seed = feature_fraction_seed,
    linear_tree = linear_tree,
    linear_lambda = linear_lambda,
    max_cat_threshold = max_cat_threshold,
    min_data_per_group = min_data_per_group,
    alpha = alpha,
    deterministic = deterministic,
    objective_seed = objective_seed,
    force_row_wise = force_row_wise,
    histogram_pool_size = histogram_pool_size,
    pos_bagging_fraction = pos_bagging_fraction,
    neg_bagging_fraction = neg_bagging_fraction,
    bagging_seed = bagging_seed,
    cegb_tradeoff = cegb_tradeoff,
    cegb_penalty_split = cegb_penalty_split,
    cegb_penalty_feature_lazy = cegb_penalty_feature_lazy,
    cegb_penalty_feature_coupled = cegb_penalty_feature_coupled,
    use_quantized_grad = use_quantized_grad,
    num_grad_quant_bins = num_grad_quant_bins,
    quant_train_renew_leaf = quant_train_renew_leaf,
    stochastic_rounding = stochastic_rounding,
    monotone_constraints = monotone_constraints,
    monotone_constraints_method = monotone_constraints_method,
    monotone_penalty = monotone_penalty,
    interaction_constraints = interaction_constraints,
    feature_contri = feature_contri,
    min_data_in_leaf = min_data_in_leaf,
    min_sum_hessian_in_leaf = min_sum_hessian_in_leaf,
    min_gain_to_split = min_gain_to_split,
    max_delta_step = max_delta_step,
    path_smooth = path_smooth,
    extra_trees = extra_trees,
    extra_seed = extra_seed,
    max_bin = max_bin,
    min_data_in_bin = min_data_in_bin,
    use_missing = use_missing,
    zero_as_missing = zero_as_missing,
    cat_l2 = cat_l2,
    cat_smooth = cat_smooth,
    max_cat_to_onehot = max_cat_to_onehot,
    boosting = boosting,
    data_sample_strategy = data_sample_strategy,
    drop_rate = drop_rate,
    max_drop = max_drop,
    skip_drop = skip_drop,
    uniform_drop = uniform_drop,
    xgboost_dart_mode = xgboost_dart_mode,
    drop_seed = drop_seed,
    top_rate = top_rate,
    other_rate = other_rate,
    tweedie_variance_power = tweedie_variance_power,
    fair_c = fair_c,
    poisson_max_delta_step = poisson_max_delta_step,
    sigmoid = sigmoid,
    boost_from_average = boost_from_average,
    reg_sqrt = reg_sqrt,
    ifw_lightgbm = ifw_lightgbm,
    alpha_glmnet = alpha_glmnet,
    lambda_glmnet = lambda_glmnet,
    ifw_glmnet = ifw_glmnet,
    ifw = ifw
  )
} # /rtemis::setup_LightRuleFit


# %% IsotonicHyperparameters ----
#' @title IsotonicHyperparameters
#'
#' @description
#' Hyperparameters subclass for Isotonic Regression.
#'
#' @author EDG
#' @keywords internal
#' @noRd
IsotonicHyperparameters <- schema_class(
  name = "IsotonicHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("Isotonic"),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    )
  ),
  reporting = list(primary = character()),
  publication = SchemaPublication(
    role = "leaf",
    description = "Isotonic regression.",
    order = 16L
  )
) # /rtemis::IsotonicHyperparameters


# %% setup_Isotonic ----
#' Setup Isotonic Hyperparameters
#'
#' Setup hyperparameters for Isotonic Regression.
#'
#' Isotonic regression has no hyperparameters.
#'
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return IsotonicHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' isotonic_hyperparams <- setup_Isotonic(ifw = TRUE)
#' isotonic_hyperparams
setup_Isotonic <- function(ifw = FALSE) {
  apply_setup_defaults(IsotonicHyperparameters)
  IsotonicHyperparameters(ifw = ifw)
} # /rtemis::setup_Isotonic


# %% LogisticCalibrationHyperparameters ----
#' @title LogisticCalibrationHyperparameters
#'
#' @description
#' Hyperparameters subclass for logistic calibration.
#'
#' The class has no hyperparameters. It declares no `ifw`, because weights that
#' change the class frequencies change the frequencies that the calibrated
#' probabilities are to match.
#'
#' @author EDG
#' @keywords internal
#' @noRd
LogisticCalibrationHyperparameters <- schema_class(
  name = "LogisticCalibrationHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("LogisticCalibration")
  ),
  reporting = list(primary = character()),
  publication = SchemaPublication(
    role = "leaf",
    description = "Logistic calibration (intercept and slope on the log-odds).",
    order = 30L
  )
) # /rtemis::LogisticCalibrationHyperparameters


# %% setup_LogisticCalibration ----
#' Setup LogisticCalibration Hyperparameters
#'
#' Setup logistic calibration, a calibrator of the predicted probabilities of a
#' binary classification. Pass it to [calibrate].
#'
#' The log-odds of the calibrated probability are linear in the log-odds of the
#' predicted probability `p`: `logit(calibrated) = intercept + slope * logit(p)`.
#' An intercept of 0 with a slope of 1 leaves the probabilities as they are. A
#' slope below 1 corrects probabilities that are too extreme, and an intercept
#' other than 0 corrects a wrong overall frequency. With two estimated values it
#' needs fewer calibration cases than [setup_Isotonic], and it cannot correct a
#' distortion of another shape. The method is also known as logistic
#' recalibration, and as Platt or sigmoid scaling of the log-odds.
#'
#' Logistic calibration has no hyperparameters. The algorithm takes a binary
#' outcome and one numeric predictor between 0 and 1, and:
#'
#' * holds predicted probabilities at least `1 / (2 * n)` away from 0 and 1, `n`
#'   being the number of calibration cases, since the log-odds of 0 and 1 are
#'   infinite. The same bound applies to new cases, so cases beyond it receive
#'   the same calibrated probability.
#' * fits the smoothed outcomes of Platt (1999), `(n1 + 1) / (n1 + 2)` for the
#'   `n1` cases of the positive class and `1 / (n0 + 2)` for the `n0` others,
#'   which gives finite estimates where the probabilities separate the classes.
#' * holds the slope at 0 or above, so the order of the cases is never reversed.
#'   Where the calibration cases show no increasing relation, the slope is 0,
#'   every case receives the same probability, and a warning says so.
#'
#' @return LogisticCalibrationHyperparameters object.
#'
#' @references
#' Platt J (1999). "Probabilistic outputs for support vector machines and
#' comparisons to regularized likelihood methods." In *Advances in Large Margin
#' Classifiers*, 61-74. MIT Press.
#'
#' Cox DR (1958). "Two further applications of a model for binary regression."
#' *Biometrika*, 45(3/4), 562-565. \doi{10.1093/biomet/45.3-4.562}
#'
#' @author EDG
#' @export
#' @examples
#' set.seed(2026)
#' dat <- data.frame(x1 = rnorm(300), x2 = rnorm(300))
#' dat[["y"]] <- factor(rbinom(300, 1L, plogis(dat[["x1"]] - dat[["x2"]])))
#' mod <- train(dat[1:150, ], hyperparameters = setup_GLM())
#' calibrate(
#'   mod,
#'   hyperparameters = setup_LogisticCalibration(),
#'   calibration = dat[151:300, ]
#' )
setup_LogisticCalibration <- function() {
  apply_setup_defaults(LogisticCalibrationHyperparameters)
  LogisticCalibrationHyperparameters()
} # /rtemis::setup_LogisticCalibration


# %% LinearSVMHyperparameters ----
#' @title LinearSVMHyperparameters
#'
#' @description
#' Hyperparameters subclass for SVM with linear kernel. The kernel is a
#' constant: determined by the class, not settable.
#'
#' @author EDG
#' @keywords internal
#' @noRd
LinearSVMHyperparameters <- schema_class(
  name = "LinearSVMHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("LinearSVM"),
    kernel = prop_const(
      "linear",
      description = "SVM kernel; determined by the class."
    ),
    cost = prop_float(
      1,
      exclusive_min = 0,
      tunable = TRUE,
      description = "Cost of constraints violation."
    ),
    scale = prop_boolean(
      TRUE,
      description = "Standardize each feature, and the outcome of a regression, to zero mean and unit variance inside the fit."
    ),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    )
  ),
  reporting = list(primary = c("cost")),
  publication = SchemaPublication(
    role = "leaf",
    description = "SVM with linear kernel (e1071).",
    order = 7L
  )
) # /rtemis::LinearSVMHyperparameters

# %% setup_LinearSVM ----
#' Setup LinearSVM Hyperparameters
#'
#' Setup hyperparameters for LinearSVM training.
#'
#' Get more information from [e1071::svm].
#'
#' @param cost (Tunable) Numeric (0, Inf): Cost of constraints violation.
#' @param scale Logical: If TRUE, standardize each feature, and the outcome of
#' a regression, to zero mean and unit variance inside the fit. The fitted
#' model's coefficients and support vectors are on the standardized scale.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return LinearSVMHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' linear_svm_hyperparams <- setup_LinearSVM(cost = 0.5, ifw = TRUE)
#' linear_svm_hyperparams
setup_LinearSVM <- function(
  cost = 1,
  scale = TRUE,
  ifw = FALSE
) {
  apply_setup_defaults(LinearSVMHyperparameters)
  LinearSVMHyperparameters(
    cost = cost,
    scale = scale,
    ifw = ifw
  )
} # /setup_LinearSVM


# %% RadialSVMHyperparameters ----
#' @title RadialSVMHyperparameters
#'
#' @description
#' Hyperparameters subclass for SVM with radial kernel. The kernel is a
#' constant: determined by the class, not settable.
#'
#' @author EDG
#' @keywords internal
#' @noRd
RadialSVMHyperparameters <- schema_class(
  name = "RadialSVMHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("RadialSVM"),
    kernel = prop_const(
      "radial",
      description = "SVM kernel; determined by the class."
    ),
    cost = prop_float(
      1,
      exclusive_min = 0,
      tunable = TRUE,
      description = "Cost of constraints violation."
    ),
    gamma = prop_float(
      0.01,
      exclusive_min = 0,
      tunable = TRUE,
      description = "Kernel coefficient."
    ),
    scale = prop_boolean(
      TRUE,
      description = "Standardize each feature, and the outcome of a regression, to zero mean and unit variance inside the fit."
    ),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    )
  ),
  reporting = list(primary = c("cost", "gamma")),
  publication = SchemaPublication(
    role = "leaf",
    description = "SVM with radial kernel (e1071).",
    order = 8L
  )
) # /rtemis::RadialSVMHyperparameters

# %% setup_RadialSVM ----
#' Setup RadialSVM Hyperparameters
#'
#' Setup hyperparameters for RadialSVM training.
#'
#' Get more information from [e1071::svm].
#'
#' @param cost (Tunable) Numeric (0, Inf): Cost of constraints violation.
#' @param gamma (Tunable) Numeric (0, Inf): Kernel coefficient.
#' @param scale Logical: If TRUE, standardize each feature, and the outcome of
#' a regression, to zero mean and unit variance inside the fit. The fitted
#' model's coefficients and support vectors are on the standardized scale.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return RadialSVMHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' radial_svm_hyperparams <- setup_RadialSVM(cost = 10, gamma = 0.1, ifw = TRUE)
#' radial_svm_hyperparams
setup_RadialSVM <- function(
  cost = 1,
  gamma = 0.01,
  scale = TRUE,
  ifw = FALSE
) {
  apply_setup_defaults(RadialSVMHyperparameters)
  RadialSVMHyperparameters(
    cost = cost,
    gamma = gamma,
    scale = scale,
    ifw = ifw
  )
} # /setup_RadialSVM


# %% MLP_SHAPES ----
# Profiles the hidden-layer widths can be generated in. The vocabulary is
# Talos's (<https://mikkokotila.github.io/slate/#shapes>), by way of
# AutoPyTorch's `get_shaped_neuron_counts()`, with Talos's "brick" named
# `constant`, the name the tabular deep-learning benchmarks use.
MLP_SHAPES <- c(
  "funnel",
  "constant",
  "triangle",
  "long_funnel",
  "diamond",
  "hexagon",
  "stairs"
)


# %% MLPHyperparameters ----
#' @title MLPHyperparameters
#'
#' @description
#' Hyperparameters subclass for MLP, a multilayer perceptron built and trained
#' with `torch`.
#'
#' The hidden architecture is given in one of two mutually exclusive ways:
#' `hidden_units` states the widths directly, or the `shape_*` trio generates
#' them. `setup_MLP()` rejects supplying both. The check belongs to
#' `setup_MLP()` and not to this class's validator: training resolves the widths
#' into `hidden_units`, so a fitted object carries both. Every path that builds
#' one of these from user input, including `.list_to_Hyperparameters()`, goes
#' through `setup_MLP()`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
MLPHyperparameters <- schema_class(
  name = "MLPHyperparameters",
  parent = Hyperparameters,
  properties = c(
    list(
      algorithm = prop_algorithm("MLP"),
      # Architecture ----
      hidden_units = prop_integer(
        NULL,
        min = 1L,
        nullable = TRUE,
        tunable = TRUE,
        vector = TRUE,
        description = "Units in each hidden layer, one value per layer, so the length is the depth. Unset generates the widths from the shape settings."
      ),
      shape = prop_string(
        NULL,
        enum = MLP_SHAPES,
        nullable = TRUE,
        tunable = TRUE,
        description = "Profile of the generated hidden layer widths. Ignored when hidden_units is set. Unset uses funnel where hidden_units is unset."
      ),
      shape_layers = prop_integer(
        NULL,
        min = 1L,
        nullable = TRUE,
        tunable = TRUE,
        description = "Number of hidden layers to generate. Ignored when hidden_units is set. Unset uses 3 where hidden_units is unset."
      ),
      shape_max_units = prop_integer(
        NULL,
        min = 1L,
        nullable = TRUE,
        tunable = TRUE,
        description = "Widest generated hidden layer. Ignored when hidden_units is set. Unset derives it from the encoded input width where hidden_units is unset."
      )
    ),
    torch_layer_props(tunable = TRUE),
    list(
      norm_first = prop_boolean(
        FALSE,
        description = "Normalize before the activation rather than after it."
      ),
      bias = prop_boolean(
        TRUE,
        description = "Give every hidden layer and the output layer a bias term."
      ),
      residual = prop_boolean(
        FALSE,
        tunable = TRUE,
        description = "Add a residual connection around every hidden layer, projected when the layer changes width."
      )
    ),
    # Regularization ----
    torch_regularization_props(
      tunable = TRUE,
      input_dropout_description = "Dropout probability applied to the encoded input."
    ),
    list(
      l1_penalty = prop_float(
        0,
        min = 0,
        tunable = TRUE,
        description = "L1 penalty on the linear weights, added to the loss. Not interchangeable with weight_decay, which is L2."
      ),
      # Categorical embeddings ----
      embeddings = prop_boolean(
        TRUE,
        description = "Represent each categorical feature by a learned embedding. Disabling it one-hot encodes them instead."
      ),
      embedding_dim = prop_integer(
        NULL,
        min = 1L,
        nullable = TRUE,
        tunable = TRUE,
        description = "Width of every embedding. Unset sizes each from its feature's cardinality."
      ),
      embedding_dropout = prop_float(
        0,
        min = 0,
        exclusive_max = 1,
        tunable = TRUE,
        description = "Dropout probability applied to the concatenated embeddings."
      )
    ),
    # Optimization ----
    torch_optimization_props(
      tunable = TRUE,
      patience_description = "Epochs without validation improvement before stopping early. Requires validation data; without it the fit runs the full epoch budget."
    ),
    list(
      loss = prop_string(
        NULL,
        enum = TORCH_LOSSES,
        nullable = TRUE,
        default_on_null = TRUE,
        description = "Training objective. Unset sets it from the outcome type."
      ),
      # Execution ----
      seed = prop_integer(
        NULL,
        nullable = TRUE,
        description = "Random seed for weight initialization, dropout, and batch shuffling. Unset leaves them drawn from the ambient RNG."
      ),
      num_workers = prop_integer(
        0L,
        min = 0L,
        description = "Subprocesses used to load batches. 0 loads them in the main process."
      ),
      drop_last = prop_boolean(
        FALSE,
        description = "Drop the last incomplete batch of each training epoch."
      ),
      ifw = prop_boolean(
        FALSE,
        tunable = TRUE,
        description = "Inverse Frequency Weighting in classification."
      )
    )
  ),
  validator = function(self) {
    check_applies_when(self)
  },
  reporting = list(
    primary = c(
      "hidden_units",
      "shape",
      "shape_layers",
      "shape_max_units",
      "activation",
      "dropout",
      "weight_decay",
      "optimizer",
      "lr",
      "batch_size",
      "max_epochs"
    )
  ),
  publication = SchemaPublication(
    role = "leaf",
    description = "Multilayer perceptron (torch).",
    order = 17L
  )
) # /rtemis::MLPHyperparameters


# %% setup_MLP ----
#' Setup MLP Hyperparameters
#'
#' Setup hyperparameters for MLP (Multilayer Perceptron) training.
#'
#' A fully connected feedforward network built and trained with `torch`, for
#' regression and for binary and multiclass classification.
#'
#' **Architecture.** Give the hidden layers directly with `hidden_units` --
#' `c(256L, 128L, 64L)` is three layers of those widths -- or leave it NULL and
#' let `shape`, `shape_layers` and `shape_max_units` generate them. Setting both
#' is an error. The generated profiles are
#' `funnel` (a linear taper from the widest layer down to a third of it),
#' `constant`, `triangle` (a linear rise from the input width), `long_funnel`,
#' `diamond`, `hexagon` and `stairs`; the vocabulary is Talos's, by way of
#' AutoPyTorch. `shape_max_units` defaults to four times the encoded input
#' width, clamped to \[64, 512\] and never below that width.
#'
#' The published tabular deep-learning benchmarks tune constant-width MLPs;
#' `shape = "constant"` reproduces that architecture. The default is
#' `funnel`.
#'
#' **Tuning.** `hidden_units` is tunable like any other hyperparameter, with one
#' architecture per candidate:
#' `setup_MLP(hidden_units = tune_over(c(64L, 32L), c(128L, 64L, 32L)))`. A
#' single bare vector there is one architecture, not a set of candidates, and is
#' rejected as such.
#'
#' **Categorical features** are represented by learned embeddings, each sized
#' `min(600, round(1.6 * cardinality^0.56))` unless `embedding_dim` fixes them
#' all. `embeddings = FALSE` one-hot encodes them. Numeric features are always
#' centered and scaled, and the fitted encoder is re-applied at predict time.
#'
#' **Device and reproducibility.** The device is the execution config's: see the
#' `device` argument of [setup_FutureExecution]. Unset picks `cuda` where
#' available and `cpu` otherwise, and [train] names the one it resolved. `"mps"`,
#' the Apple silicon GPU, runs only when named. In rtemis benchmarks on an Apple M5
#' the CPU was faster for every network narrower than about 1024 units or
#' trained in batches smaller than about 2048 cases, often by 2 to 5 times; with
#' both, and thousands of features, `"mps"` was faster by up to about 25%. It
#' also slows down across many fits in one R session. Try it for a wide network
#' on wide data. A `seed` governs weight initialization and batch shuffling on
#' `mps` but **not dropout**, so a seeded `mps` fit reproduces exactly until a
#' dropout rate is non-zero. That combination warns.
#'
#' **Early stopping** needs a validation set: pass `dat_validation` to [train],
#' and the fit keeps the weights of the best validation epoch rather than the
#' last. Without one it runs the full `max_epochs` and `patience` has no effect.
#'
#' **`l1_penalty` is not `weight_decay`.** `weight_decay` is the L2 term the
#' torch optimizer applies, decoupled from the gradient under `adamw`;
#' `l1_penalty` has no torch equivalent and is accumulated over the linear
#' weights and added to the loss.
#'
#' **Batch normalization and dropout** can degrade training when combined; both
#' are off by default.
#'
#' **The scheduler takes no settings of its own** -- each configures itself from
#' the run's budget: `step` decays by 0.1 every `max_epochs / 3` epochs,
#' `cosine_annealing` anneals over `max_epochs`, `one_cycle` peaks at `lr` over
#' the run's real step count, and `reduce_on_plateau` decays by 0.1 after half
#' the early-stopping patience.
#'
#' `get_varimp()` returns NULL: a torch MLP has no native importance measure.
#'
#' @param hidden_units (Tunable) Optional Integer [1, Inf) vector: Units in each hidden layer, one value per layer. NULL generates the widths from the shape settings.
#' @param shape (Tunable) Optional Character \{"funnel", "constant", "triangle", "long_funnel", "diamond", "hexagon", "stairs"\}: Profile of the generated hidden layer widths. Ignored when `hidden_units` is set. NULL uses "funnel" where `hidden_units` is NULL.
#' @param shape_layers (Tunable) Optional Integer [1, Inf): Number of hidden layers to generate. Ignored when `hidden_units` is set. NULL uses 3 where `hidden_units` is NULL.
#' @param shape_max_units (Tunable) Optional Integer [1, Inf): Widest generated hidden layer. Ignored when `hidden_units` is set. NULL derives it from the encoded input width where `hidden_units` is NULL.
#' @param activation (Tunable) Character \{"relu", "gelu", "silu", "elu", "selu", "leaky_relu", "tanh"\}: Activation applied after every hidden layer.
#' @param norm (Tunable) Optional Character \{"batch_norm", "layer_norm"\}: Normalization applied in every hidden layer. NULL applies none.
#' @param norm_first Logical: If TRUE, normalize before the activation rather than after it.
#' @param bias Logical: If TRUE, give every hidden layer and the output layer a bias term.
#' @param residual (Tunable) Logical: If TRUE, add a residual connection around every hidden layer, projected when the layer changes width.
#' @param dropout (Tunable) Numeric [0, 1): Dropout probability applied after every hidden layer.
#' @param input_dropout (Tunable) Numeric [0, 1): Dropout probability applied to the encoded input.
#' @param weight_decay (Tunable) Numeric [0, Inf): L2 penalty, decoupled from the gradient under the adamw optimizer.
#' @param l1_penalty (Tunable) Numeric [0, Inf): L1 penalty on the linear weights, added to the loss.
#' @param embeddings Logical: If TRUE, represent each categorical feature by a learned embedding; if FALSE, one-hot encode them.
#' @param embedding_dim (Tunable) Optional Integer [1, Inf): Width of every embedding. NULL sizes each from its feature's cardinality.
#' @param embedding_dropout (Tunable) Numeric [0, 1): Dropout probability applied to the concatenated embeddings.
#' @param optimizer (Tunable) Character \{"adamw", "adam", "sgd", "rmsprop"\}: Optimization algorithm.
#' @param lr (Tunable) Numeric (0, Inf): Learning rate.
#' @param beta1 Optional Numeric [0, 1): Exponential decay rate of the first moment estimate. Applies to the adam and adamw optimizers.
#' @param beta2 Optional Numeric [0, 1): Exponential decay rate of the second moment estimate. Applies to the adam and adamw optimizers.
#' @param eps Optional Numeric (0, Inf): Term added to the denominator for numerical stability. Applies to the adam, adamw, and rmsprop optimizers.
#' @param momentum Optional Numeric [0, Inf): Momentum factor. Applies to the sgd and rmsprop optimizers.
#' @param lr_scheduler Optional Character \{"step", "cosine_annealing", "one_cycle", "reduce_on_plateau"\}: Learning-rate schedule. NULL holds the learning rate fixed.
#' @param batch_size (Tunable) Integer [1, Inf): Cases per optimization step.
#' @param max_epochs (Tunable) Integer [1, Inf): Largest number of passes over the training set.
#' @param patience Integer [1, Inf): Epochs without validation improvement before stopping early.
#' @param max_grad_norm (Tunable) Optional Numeric (0, Inf): Clip the gradient norm to this value before each step. NULL does not clip.
#' @param loss Optional Character \{"mse", "l1", "smooth_l1", "cross_entropy"\}: Training objective. NULL sets it from the outcome type.
#' @param seed Optional Integer: Random seed for weight initialization, dropout, and batch shuffling.
#' @param num_workers Integer [0, Inf): Subprocesses used to load batches.
#' @param drop_last Logical: If TRUE, drop the last incomplete batch of each training epoch.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return MLPHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' mlp_hyperparams <- setup_MLP(hidden_units = c(64L, 32L), max_epochs = 20L)
#' mlp_hyperparams
setup_MLP <- function(
  # tunable
  hidden_units = NULL,
  shape = NULL,
  shape_layers = NULL,
  shape_max_units = NULL,
  activation = "relu",
  norm = NULL,
  residual = FALSE,
  dropout = 0,
  input_dropout = 0,
  weight_decay = 0,
  l1_penalty = 0,
  embedding_dim = NULL,
  embedding_dropout = 0,
  optimizer = "adamw",
  lr = 1e-3,
  batch_size = 256L,
  max_epochs = 100L,
  max_grad_norm = NULL,
  ifw = FALSE,
  # fixed
  norm_first = FALSE,
  bias = TRUE,
  embeddings = TRUE,
  beta1 = NULL,
  beta2 = NULL,
  eps = NULL,
  momentum = NULL,
  lr_scheduler = NULL,
  patience = 10L,
  loss = NULL,
  seed = NULL,
  num_workers = 0L,
  drop_last = FALSE
) {
  apply_setup_defaults(MLPHyperparameters)
  hidden_units <- clean_posint(hidden_units)
  shape_layers <- clean_posint(shape_layers)
  shape_max_units <- clean_posint(shape_max_units)
  embedding_dim <- clean_posint(embedding_dim)
  batch_size <- clean_posint(batch_size)
  max_epochs <- clean_posint(max_epochs)
  patience <- clean_posint(patience)
  seed <- clean_int(seed)
  num_workers <- clean_int(num_workers)
  # The two architecture paths are mutually exclusive. Checked here, not in
  # the class validator: training writes the resolved widths back into
  # `hidden_units`, so a fitted object holds both. Every path that builds these
  # from user input arrives here, `.list_to_Hyperparameters()` included.
  shape_given <- c(
    shape = !is.null(shape),
    shape_layers = !is.null(shape_layers),
    shape_max_units = !is.null(shape_max_units)
  )
  if (!is.null(hidden_units) && any(shape_given)) {
    rtemis.core::abort(
      "`hidden_units` and ",
      paste0("`", names(shape_given)[shape_given], "`", collapse = ", "),
      " are two ways to give the same thing.\n",
      "Set `hidden_units` for the widths themselves, or leave it NULL and set `shape` / `shape_layers` / `shape_max_units` to generate them.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  MLPHyperparameters(
    hidden_units = hidden_units,
    shape = shape,
    shape_layers = shape_layers,
    shape_max_units = shape_max_units,
    activation = activation,
    norm = norm,
    norm_first = norm_first,
    bias = bias,
    residual = residual,
    dropout = dropout,
    input_dropout = input_dropout,
    weight_decay = weight_decay,
    l1_penalty = l1_penalty,
    embeddings = embeddings,
    embedding_dim = embedding_dim,
    embedding_dropout = embedding_dropout,
    optimizer = optimizer,
    lr = lr,
    beta1 = beta1,
    beta2 = beta2,
    eps = eps,
    momentum = momentum,
    lr_scheduler = lr_scheduler,
    batch_size = batch_size,
    max_epochs = max_epochs,
    patience = patience,
    max_grad_norm = max_grad_norm,
    loss = loss,
    seed = seed,
    num_workers = num_workers,
    drop_last = drop_last,
    ifw = ifw
  )
} # /setup_MLP


# %% TabNetHyperparameters ----
#' @title TabNetHyperparameters
#'
#' @description
#' Hyperparameters subclass for TabNet. `optimizer` and `lr_scheduler`
#' accept either a character name or a torch function, so they are plain
#' properties (non-tunable, excluded from schema generation).
#'
#' @author EDG
#' @keywords internal
#' @noRd
TabNetHyperparameters <- schema_class(
  name = "TabNetHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("TabNet"),
    batch_size = prop_integer(
      500L,
      min = 1L,
      tunable = TRUE,
      description = "Batch size."
    ),
    penalty = prop_float(
      0.001,
      min = 0,
      tunable = TRUE,
      description = "Sparsity regularization penalty."
    ),
    clip_value = prop_float(
      NULL,
      nullable = TRUE,
      tunable = TRUE,
      description = "Gradient clip value. Unset clips no gradients."
    ),
    loss = prop_string(
      "auto",
      tunable = TRUE,
      description = "Loss function. auto = set from outcome type."
    ),
    epochs = prop_integer(
      50L,
      min = 1L,
      tunable = TRUE,
      description = "Number of training epochs."
    ),
    drop_last = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Drop the last incomplete batch."
    ),
    decision_width = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      tunable = TRUE,
      description = "Decision prediction layer width. Unset uses attention_width, or 8 where both are unset."
    ),
    attention_width = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      tunable = TRUE,
      description = "Attention embedding width. Unset uses decision_width, or 8 where both are unset."
    ),
    num_steps = prop_integer(
      3L,
      min = 1L,
      tunable = TRUE,
      description = "Number of decision steps."
    ),
    feature_reusage = prop_float(
      1.3,
      min = 0,
      tunable = TRUE,
      description = "Feature reusage coefficient."
    ),
    mask_type = prop_string(
      "sparsemax",
      enum = c("sparsemax", "entmax"),
      tunable = TRUE,
      description = "Masking function."
    ),
    virtual_batch_size = prop_integer(
      65536L,
      min = 1L,
      tunable = TRUE,
      description = "Virtual batch size (ghost batch normalization)."
    ),
    valid_split = prop_float(
      0,
      min = 0,
      exclusive_max = 1,
      tunable = TRUE,
      description = "Fraction of data used for (tabnet-internal) validation."
    ),
    learn_rate = prop_float(
      0.02,
      exclusive_min = 0,
      tunable = TRUE,
      description = "Learning rate."
    ),
    optimizer = prop_string(
      "adam",
      description = "Optimizer name, resolved by the tabnet backend."
    ),
    lr_scheduler = prop_string(
      NULL,
      enum = c("step", "reduce_on_plateau"),
      nullable = TRUE,
      description = "Learning-rate scheduler. Unset applies no schedule."
    ),
    lr_decay = prop_float(
      0.1,
      min = 0,
      max = 1,
      tunable = TRUE,
      description = "Learning rate decay."
    ),
    step_size = prop_integer(
      30L,
      min = 1L,
      tunable = TRUE,
      description = "Learning rate scheduler step size."
    ),
    checkpoint_epochs = prop_integer(
      10L,
      min = 1L,
      tunable = TRUE,
      description = "Checkpoint interval in epochs."
    ),
    cat_emb_dim = prop_integer(
      1L,
      min = 1L,
      tunable = TRUE,
      description = "Categorical embedding dimension."
    ),
    num_independent = prop_integer(
      2L,
      min = 1L,
      tunable = TRUE,
      description = "Number of independent GLU layers at each encoder step."
    ),
    num_shared = prop_integer(
      2L,
      min = 1L,
      tunable = TRUE,
      description = "Number of shared GLU layers at each encoder step."
    ),
    num_independent_decoder = prop_integer(
      1L,
      min = 1L,
      tunable = TRUE,
      description = "Number of independent GLU layers for pretraining."
    ),
    num_shared_decoder = prop_integer(
      1L,
      min = 1L,
      tunable = TRUE,
      description = "Number of shared GLU layers for pretraining."
    ),
    momentum = prop_float(
      0.02,
      min = 0,
      tunable = TRUE,
      description = "Momentum for batch normalization."
    ),
    pretraining_ratio = prop_float(
      0.5,
      min = 0,
      max = 1,
      tunable = TRUE,
      description = "Ratio of features to mask during pretraining."
    ),
    importance_sample_size = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      tunable = TRUE,
      applies_when = list(skip_importance = FALSE),
      description = "Cases drawn, with replacement, from the training cases left after the validation split to compute feature importance. Unset draws as many as there are such cases, at most 100,000."
    ),
    early_stopping_monitor = prop_string(
      "auto",
      enum = c("auto", "valid_loss", "train_loss"),
      tunable = TRUE,
      description = "Metric monitored for early stopping."
    ),
    early_stopping_tolerance = prop_float(
      0,
      min = 0,
      tunable = TRUE,
      description = "Minimum relative improvement to reset the patience counter."
    ),
    early_stopping_patience = prop_integer(
      0L,
      min = 0L,
      tunable = TRUE,
      description = "Number of epochs without improvement before stopping."
    ),
    num_workers = prop_integer(
      0L,
      min = 0L,
      description = "Number of subprocesses for data loading."
    ),
    skip_importance = prop_boolean(
      FALSE,
      description = "Skip importance calculation."
    ),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    )
  ),
  validator = function(self) check_applies_when(self),
  reporting = list(
    primary = c(
      "decision_width",
      "attention_width",
      "num_steps",
      "feature_reusage",
      "penalty",
      "learn_rate",
      "batch_size",
      "epochs"
    )
  ),
  publication = SchemaPublication(
    role = "leaf",
    description = "TabNet neural network.",
    order = 18L
  )
) # /rtemis::TabNetHyperparameters


# %% setup_TabNet ----
#' Setup TabNet Hyperparameters
#'
#' Setup hyperparameters for TabNet training.
#'
#' `tabnet` takes no case weights, so `ifw` cannot be honored: enabling it, or
#' passing `weights` to [train], makes training abort.
#'
# Get more information from [tabnet::tabnet_config]
#'
#' @param batch_size (Tunable) Integer [1, Inf): Batch size.
#' @param penalty (Tunable) Numeric [0, Inf): Regularization penalty.
#' @param clip_value (Tunable) Optional Numeric: Gradient clip value. NULL clips no gradients.
#' @param loss (Tunable) Character: Loss function.
#' @param epochs (Tunable) Integer [1, Inf): Number of epochs.
#' @param drop_last (Tunable) Logical: If TRUE, drop last batch.
#' @param decision_width (Tunable) Optional Integer [1, Inf): Decision prediction layer width. NULL uses `attention_width`, or 8 where both are NULL.
#' @param attention_width (Tunable) Optional Integer [1, Inf): Attention embedding width. NULL uses `decision_width`, or 8 where both are NULL.
#' @param num_steps (Tunable) Integer [1, Inf): Number of steps.
#' @param feature_reusage (Tunable) Numeric [0, Inf): Feature reusage.
#' @param mask_type (Tunable) Character \{"sparsemax", "entmax"\}: Mask type.
#' @param virtual_batch_size (Tunable) Integer [1, Inf): Virtual batch size.
#' @param valid_split (Tunable) Numeric [0, 1): Validation split.
#' @param learn_rate (Tunable) Numeric (0, Inf): Learning rate.
#' @param optimizer Character: Optimizer name, resolved by the tabnet backend.
#' @param lr_scheduler Optional Character \{"step", "reduce_on_plateau"\}: Learning-rate scheduler.
#' @param lr_decay (Tunable) Numeric \[0, 1\]: Learning rate decay.
#' @param step_size (Tunable) Integer [1, Inf): Step size.
#' @param checkpoint_epochs (Tunable) Integer [1, Inf): Checkpoint epochs.
#' @param cat_emb_dim (Tunable) Integer [1, Inf): Categorical embedding dimension.
#' @param num_independent (Tunable) Integer [1, Inf): Number of independent Gated Linear Units (GLU)
#' at each step of the encoder.
#' @param num_shared (Tunable) Integer [1, Inf): Number of shared Gated Linear Units (GLU) at each
#' step of the encoder.
#' @param num_independent_decoder (Tunable) Integer [1, Inf): Number of independent GLU layers for
#' pretraining.
#' @param num_shared_decoder (Tunable) Integer [1, Inf): Number of shared GLU layers for
#' pretraining.
#' @param momentum (Tunable) Numeric [0, Inf): Momentum.
#' @param pretraining_ratio (Tunable) Numeric \[0, 1\]: Pretraining ratio.
#' @param device Optional Character: Deprecated and ignored. Set the compute device in the
#' `execution_config` passed to [train], e.g. `setup_FutureExecution(device =
#' "mps")`. Unset there, TabNet uses `"cuda"` where available and `"cpu"`
#' otherwise; the Apple silicon GPU, slower than the CPU for TabNet at every size
#' rtemis benchmarked, runs only when named.
#' @param importance_sample_size (Tunable) Optional Integer [1, Inf): Cases drawn, with replacement, from the training cases left after the validation split to compute feature importance. Unset draws as many as there are such cases, at most 100,000. Applies only when `skip_importance` is FALSE.
#' @param early_stopping_monitor (Tunable) Character \{"auto", "valid_loss", "train_loss"\}: Early stopping monitor.
#' @param early_stopping_tolerance (Tunable) Numeric [0, Inf): Minimum relative improvement to reset the patience
#' counter.
#' @param early_stopping_patience (Tunable) Integer [0, Inf): Number of epochs without improving before
#' stopping.
#' @param num_workers Integer [0, Inf): Number of subprocesses for data loading.
#' @param skip_importance Logical: If TRUE, skip importance calculation.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return TabNetHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' tabnet_hyperparams <- setup_TabNet(epochs = 100L, learn_rate = 0.01)
#' tabnet_hyperparams
setup_TabNet <- function(
  batch_size = 500L,
  penalty = 0.001,
  clip_value = NULL,
  loss = "auto",
  epochs = 50L,
  drop_last = FALSE,
  decision_width = NULL,
  attention_width = NULL,
  num_steps = 3L,
  feature_reusage = 1.3,
  mask_type = "sparsemax",
  virtual_batch_size = 65536L, # 256^2
  valid_split = 0,
  learn_rate = 0.02,
  optimizer = "adam",
  lr_scheduler = NULL,
  lr_decay = 0.1,
  step_size = 30L,
  checkpoint_epochs = 10L,
  cat_emb_dim = 1L,
  num_independent = 2L,
  num_shared = 2L,
  num_independent_decoder = 1L,
  num_shared_decoder = 1L,
  momentum = 0.02,
  pretraining_ratio = 0.5,
  device = NULL,
  importance_sample_size = NULL,
  early_stopping_monitor = "auto",
  early_stopping_tolerance = 0,
  early_stopping_patience = 0L,
  num_workers = 0L,
  skip_importance = FALSE,
  ifw = FALSE
) {
  apply_setup_defaults(TabNetHyperparameters)
  if (!is.null(device)) {
    .Deprecated(
      msg = paste0(
        "`setup_TabNet(device =)` is deprecated and ignored: set the compute device ",
        "in the `execution_config` passed to `train()`, e.g. ",
        "`setup_FutureExecution(device = \"cuda\")`."
      )
    )
  }
  batch_size <- clean_posint(batch_size)
  epochs <- clean_posint(epochs)
  decision_width <- clean_posint(decision_width)
  attention_width <- clean_posint(attention_width)
  num_steps <- clean_posint(num_steps)
  virtual_batch_size <- clean_posint(virtual_batch_size)
  step_size <- clean_posint(step_size)
  checkpoint_epochs <- clean_posint(checkpoint_epochs)
  cat_emb_dim <- clean_posint(cat_emb_dim)
  num_independent <- clean_posint(num_independent)
  num_shared <- clean_posint(num_shared)
  num_independent_decoder <- clean_posint(num_independent_decoder)
  num_shared_decoder <- clean_posint(num_shared_decoder)
  importance_sample_size <- clean_posint(importance_sample_size)
  early_stopping_patience <- clean_int(early_stopping_patience)
  num_workers <- clean_int(num_workers)
  TabNetHyperparameters(
    batch_size = batch_size,
    penalty = penalty,
    clip_value = clip_value,
    loss = loss,
    epochs = epochs,
    drop_last = drop_last,
    decision_width = decision_width,
    attention_width = attention_width,
    num_steps = num_steps,
    feature_reusage = feature_reusage,
    mask_type = mask_type,
    virtual_batch_size = virtual_batch_size,
    valid_split = valid_split,
    learn_rate = learn_rate,
    optimizer = optimizer,
    lr_scheduler = lr_scheduler,
    lr_decay = lr_decay,
    step_size = step_size,
    checkpoint_epochs = checkpoint_epochs,
    cat_emb_dim = cat_emb_dim,
    num_independent = num_independent,
    num_shared = num_shared,
    num_independent_decoder = num_independent_decoder,
    num_shared_decoder = num_shared_decoder,
    momentum = momentum,
    pretraining_ratio = pretraining_ratio,
    importance_sample_size = importance_sample_size,
    early_stopping_monitor = early_stopping_monitor,
    early_stopping_tolerance = early_stopping_tolerance,
    early_stopping_patience = early_stopping_patience,
    num_workers = num_workers,
    skip_importance = skip_importance,
    ifw = ifw
  )
} # /setup_TabNet

get_tabnet_config <- function(hyperparameters) {
  check_is_S7(hyperparameters, TabNetHyperparameters)
  hpr <- hyperparameters@hyperparameters
  hpr[["ifw"]] <- NULL
  do.call(tabnet::tabnet_config, hpr)
} # /get_tabnet_config


# %% RangerHyperparameters ----
#' @title RangerHyperparameters
#'
#' @description
#' Hyperparameters subclass for Ranger Random Forest. `split_select_weights`
#' (numeric vector or list of vectors), `respect_unordered_factors`
#' (character or logical), and `inbag` (list) have union / list types the
#' `prop_*` factories do not express, so they are declared as plain S7 union
#' properties (non-tunable) and their JSON Schema is supplied by hand via
#' @author EDG
#' @keywords internal
#' @noRd
RangerHyperparameters <- schema_class(
  name = "RangerHyperparameters",
  parent = Hyperparameters,
  defaults = list(
    sample_fraction = DefaultPolicy(
      kind = "expression",
      expression = list(`if` = list(list(var = "replace"), 1, 0.632))
    )
  ),
  properties = list(
    algorithm = prop_algorithm("Ranger"),
    num_trees = prop_integer(
      500L,
      min = 1L,
      tunable = TRUE,
      description = "Number of trees."
    ),
    mtry = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      tunable = TRUE,
      data_bound = "n_features",
      description = "Number of features considered at each split. Unset uses the ranger default."
    ),
    importance = prop_string(
      "impurity",
      enum = c("none", "impurity", "impurity_corrected", "permutation"),
      description = "Variable importance mode."
    ),
    write_forest = prop_boolean(
      TRUE,
      description = "Save the forest object (required for prediction)."
    ),
    probability = prop_boolean(
      FALSE,
      description = "Grow a probability forest (classification only)."
    ),
    min_node_size = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      tunable = TRUE,
      description = "Minimal node size. Unset uses the ranger default for the task type."
    ),
    min_bucket = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      description = "Fewest cases a terminal node may hold; no split creates a smaller node. Unset uses ranger's default of 1."
    ),
    max_depth = prop_integer(
      NULL,
      min = 0L,
      nullable = TRUE,
      tunable = TRUE,
      description = "Maximal tree depth. Unset or 0 means unlimited."
    ),
    replace = prop_boolean(
      TRUE,
      tunable = TRUE,
      description = "Sample with replacement."
    ),
    sample_fraction = prop_float(
      1,
      exclusive_min = 0,
      max = 1,
      tunable = TRUE,
      description = "Fraction of observations to sample per tree."
    ),
    class_weights = prop_float(
      NULL,
      min = 0,
      nullable = TRUE,
      vector = TRUE,
      data_bound = "n_classes",
      description = "Per-class weights (classification only). Unset weights every class equally."
    ),
    splitrule = prop_string(
      NULL,
      nullable = TRUE,
      tunable = TRUE,
      description = "Splitting rule (task-dependent). Unset uses the ranger default."
    ),
    num_random_splits = prop_integer(
      1L,
      min = 1L,
      tunable = TRUE,
      description = "Random splits per candidate variable (extratrees splitrule)."
    ),
    alpha = prop_float(
      0.5,
      min = 0,
      max = 1,
      tunable = TRUE,
      description = "Significance threshold to allow splitting (maxstat splitrule)."
    ),
    minprop = prop_float(
      0.1,
      min = 0,
      max = 1,
      tunable = TRUE,
      description = "Lower quantile of covariate distribution considered for splitting (maxstat splitrule)."
    ),
    poisson_tau = prop_float(
      1,
      exclusive_min = 0,
      description = "Tau parameter (poisson splitrule)."
    ),
    split_select_weights = prop_array(
      prop_float(0, min = 0, max = 1, vector = TRUE, data_bound = "n_features"),
      nullable = TRUE,
      broadcast = TRUE,
      description = "Per-feature split-selection probabilities: one vector applied to every tree, or one vector per tree. Unset gives every feature the same probability."
    ),
    always_split_variables = prop_string(
      NULL,
      nullable = TRUE,
      vector = TRUE,
      data_bound = "feature_names",
      description = "Variables always included as split candidates. Unset adds none."
    ),
    respect_unordered_factors = prop_string(
      NULL,
      enum = c("partition", "ignore", "order"),
      nullable = TRUE,
      description = "Handling of unordered factors. Unset uses the ranger default."
    ),
    scale_permutation_importance = prop_boolean(
      FALSE,
      description = "Scale permutation importance by its standard error."
    ),
    local_importance = prop_boolean(
      FALSE,
      description = "Compute local (per-observation) permutation importance."
    ),
    regularization_factor = prop_float(
      1,
      min = 0,
      tunable = TRUE,
      description = "Regularization factor penalizing variables with many split points."
    ),
    regularization_usedepth = prop_boolean(
      FALSE,
      description = "Apply the regularization factor with node depth."
    ),
    keep_inbag = prop_boolean(
      FALSE,
      description = "Record how often each observation is in-bag per tree."
    ),
    inbag = prop_array(
      prop_integer(0L, min = 0L, vector = TRUE, data_bound = "n_cases"),
      nullable = TRUE,
      description = "Manually set in-bag counts: one per-case count vector per tree. Unset draws each tree's sample by replace and sample_fraction, with the training case weights as sampling weights where training supplies them."
    ),
    holdout = prop_boolean(
      FALSE,
      description = "Hold-out mode: hold out samples with case weight 0."
    ),
    quantreg = prop_boolean(
      FALSE,
      description = "Prepare quantile prediction (regression only)."
    ),
    time_interest = prop_float(
      NULL,
      nullable = TRUE,
      vector = TRUE,
      description = "Time points of interest for survival prediction. Unset uses the observed event times."
    ),
    oob_error = prop_boolean(
      TRUE,
      description = "Compute the OOB prediction error."
    ),
    save_memory = prop_boolean(
      FALSE,
      description = "Use the memory-saving (slower) splitting mode."
    ),
    verbose = prop_boolean(
      TRUE,
      description = "Show ranger computation status."
    ),
    node_stats = prop_boolean(
      FALSE,
      description = "Save additional node statistics."
    ),
    seed = prop_integer(
      NULL,
      nullable = TRUE,
      description = "Random seed. Unset draws one from the ambient RNG."
    ),
    na_action = prop_string(
      "na.learn",
      enum = c("na.learn", "na.omit", "na.fail"),
      description = "How to handle missing values."
    ),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    )
  ),
  reporting = list(
    primary = c(
      "num_trees",
      "mtry",
      "min_node_size",
      "max_depth",
      "splitrule",
      "sample_fraction"
    )
  ),
  publication = SchemaPublication(
    role = "leaf",
    description = "Ranger random forest.",
    order = 10L
  )
) # /rtemis::RangerHyperparameters


# %% setup_Ranger ----
#' Setup Ranger Hyperparameters
#'
#' Setup hyperparameters for Ranger Random Forest training.
#'
#' Get more information from [ranger::ranger].
#'
#' For a survival outcome, the forest averages the survival curves of its trees.
#'
#' @param num_trees (Tunable) Integer [1, Inf): Number of trees.
#' @param mtry (Tunable) Optional Integer [1, Inf): Number of features to consider at each split.
#' @param importance Character \{"none", "impurity", "impurity_corrected", "permutation"\}: Variable importance mode. "impurity" is the Gini index for classification, the response variance for regression.
#' @param write_forest Logical: If TRUE, save the forest object (required for prediction). Set to FALSE to reduce memory if no prediction is intended.
#' @param probability Logical: If TRUE, grow a probability forest. Classification only.
#' @param min_node_size (Tunable) Optional Integer [1, Inf): Minimal node size. If NULL, ranger uses 1 for classification, 5 for regression, 3 for survival, and 10 for probability.
#' @param min_bucket Optional Integer [1, Inf): Fewest cases a terminal node may hold; no split creates a smaller node. Unset uses ranger's default of 1.
#' @param max_depth (Tunable) Optional Integer [0, Inf): Maximal tree depth. NULL or 0 means unlimited depth, 1 means tree stumps.
#' @param replace (Tunable) Logical: If TRUE, sample with replacement.
#' @param sample_fraction (Tunable) Numeric (0, 1]: Fraction of observations to sample. Default is 1 with replacement and 0.632 without.
#' @param class_weights Optional Numeric [0, Inf) vector: Per-class weights for classification. Length equal to the number of classes, named by class label. NULL weights every class equally.
#' @param splitrule (Tunable) Optional Character: Splitting rule. Classification: "gini", "extratrees", "hellinger"; regression: "variance", "extratrees", "maxstat", "beta"; survival: "logrank", "extratrees", "C", "maxstat".
#' @param num_random_splits (Tunable) Integer [1, Inf): Number of random splits per candidate variable, for the "extratrees" splitrule.
#' @param alpha (Tunable) Numeric \[0, 1\]: Significance threshold to allow splitting, for the "maxstat" splitrule.
#' @param minprop (Tunable) Numeric \[0, 1\]: Lower quantile of the covariate distribution considered for splitting, for the "maxstat" splitrule.
#' @param poisson_tau Numeric (0, Inf): Tau parameter, for the "poisson" regression splitrule.
#' @param split_select_weights Optional List: Per-feature probabilities of being selected for splitting, in \[0, 1\]. One vector applied to every tree, or a list of length `num_trees` with one vector per tree. NULL gives every feature the same probability.
#' @param always_split_variables Optional Character vector: Names of variables to always include as split candidates, in addition to the `mtry` variables. NULL adds none.
#' @param respect_unordered_factors Optional Character \{"partition", "ignore", "order"\}: Handling of unordered factors. "partition" considers all 2-partitions, "ignore" orders levels by first occurrence, "order" orders levels by mean response.
#' @param scale_permutation_importance Logical: If TRUE, scale permutation importance by its standard error. Permutation importance only.
#' @param local_importance Logical: If TRUE, compute local (per-observation) permutation importance.
#' @param regularization_factor (Tunable) Numeric [0, Inf): Regularization factor penalizing variables with many split points. Requires `splitrule = "variance"`.
#' @param regularization_usedepth Logical: If TRUE, apply the regularization factor with node depth. Requires `regularization_factor`.
#' @param keep_inbag Logical: If TRUE, record how often each observation is in-bag per tree.
#' @param inbag Optional List: Manually set in-bag counts; a list of length `num_trees`, each a per-case count vector. Can be used for stratified sampling. NULL draws each tree's sample by `replace` and `sample_fraction`, with the training case weights as sampling weights where [train] supplies them.
#' @param holdout Logical: If TRUE, use hold-out mode: hold out samples with case weight 0 and use them for variable importance and prediction error.
#' @param quantreg Logical: If TRUE, prepare quantile prediction (quantile regression forests). Regression only; set `keep_inbag = TRUE` for out-of-bag quantile prediction.
#' @param time_interest Optional Numeric vector: Time points of interest for survival prediction. Survival only. NULL uses the observed event times.
#' @param oob_error Logical: If TRUE, compute the OOB prediction error. Set to FALSE to save time if only the forest is needed.
#' @param save_memory Logical: If TRUE, use the memory-saving (slower) splitting mode.
#' @param verbose Logical: If TRUE, show computation status and estimated runtime.
#' @param node_stats Logical: If TRUE, save additional node statistics (terminal nodes only).
#' @param seed Optional Integer: Random seed. If NULL, the seed is generated from R. Set to 0 to ignore the R seed.
#' @param na_action Character \{"na.learn", "na.omit", "na.fail"\}: How to handle missing values. "na.learn" uses observations with missing values in splitting, treating missing as a separate category.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return RangerHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' ranger_hyperparams <- setup_Ranger(num_trees = 1000L, ifw = FALSE)
#' ranger_hyperparams
setup_Ranger <- function(
  num_trees = 500L,
  mtry = NULL,
  importance = "impurity",
  write_forest = TRUE,
  probability = FALSE,
  min_node_size = NULL,
  min_bucket = NULL,
  max_depth = NULL,
  replace = TRUE,
  sample_fraction = ifelse(replace, 1, 0.632),
  class_weights = NULL,
  splitrule = NULL,
  num_random_splits = 1L,
  alpha = 0.5,
  minprop = 0.1,
  poisson_tau = 1,
  split_select_weights = NULL,
  always_split_variables = NULL,
  respect_unordered_factors = NULL,
  scale_permutation_importance = FALSE,
  local_importance = FALSE,
  regularization_factor = 1,
  regularization_usedepth = FALSE,
  keep_inbag = FALSE,
  inbag = NULL,
  holdout = FALSE,
  quantreg = FALSE,
  time_interest = NULL,
  oob_error = TRUE,
  save_memory = FALSE,
  verbose = TRUE,
  node_stats = FALSE,
  seed = NULL,
  na_action = "na.learn",
  ifw = FALSE
) {
  apply_setup_defaults(RangerHyperparameters)
  num_trees <- clean_posint(num_trees)
  mtry <- clean_posint(mtry)
  min_node_size <- clean_posint(min_node_size)
  min_bucket <- clean_posint(min_bucket)
  max_depth <- clean_int(max_depth)
  num_random_splits <- clean_posint(num_random_splits)
  seed <- clean_int(seed)
  # One count vector per tree, cleaned element by element: a count is an
  # integer, and `list(c(1, 0, 2))` is how a user writes one.
  inbag <- clean_int(inbag)
  RangerHyperparameters(
    num_trees = num_trees,
    mtry = mtry,
    importance = importance,
    write_forest = write_forest,
    probability = probability,
    min_node_size = min_node_size,
    min_bucket = min_bucket,
    max_depth = max_depth,
    replace = replace,
    sample_fraction = sample_fraction,
    class_weights = class_weights,
    splitrule = splitrule,
    num_random_splits = num_random_splits,
    alpha = alpha,
    minprop = minprop,
    poisson_tau = poisson_tau,
    split_select_weights = split_select_weights,
    always_split_variables = always_split_variables,
    respect_unordered_factors = respect_unordered_factors,
    scale_permutation_importance = scale_permutation_importance,
    local_importance = local_importance,
    regularization_factor = regularization_factor,
    regularization_usedepth = regularization_usedepth,
    keep_inbag = keep_inbag,
    inbag = inbag,
    holdout = holdout,
    quantreg = quantreg,
    time_interest = time_interest,
    oob_error = oob_error,
    save_memory = save_memory,
    verbose = verbose,
    node_stats = node_stats,
    seed = seed,
    na_action = na_action,
    ifw = ifw
  )
} # /setup_Ranger


# %% SPLSHyperparameters ----
#' @title SPLSHyperparameters
#'
#' @description
#' Hyperparameters subclass for SPLS.
#'
#' One class covers both backends: `spls::spls` for regression and
#' `spls::splsda` for classification. `select`, `fit`, `scale_y`, `eps` and
#' `maxstep` reach the regression backend only; `classifier` reaches the
#' classification backend only. `splsda` fixes the others internally and does
#' not forward them.
#'
#' @author EDG
#' @keywords internal
#' @noRd
SPLSHyperparameters <- schema_class(
  name = "SPLSHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("SPLS"),
    k = prop_integer(
      2L,
      min = 1L,
      tunable = TRUE,
      data_bound = "n_features",
      description = "Number of latent components."
    ),
    eta = prop_float(
      0.5,
      min = 0,
      exclusive_max = 1,
      tunable = TRUE,
      description = "Sparsity threshold: higher values select fewer features."
    ),
    kappa = prop_float(
      0.5,
      min = 0,
      max = 0.5,
      tunable = TRUE,
      description = "Concavity of the surrogate direction vector problem. Used with a multivariate coded outcome, i.e. multiclass classification."
    ),
    select = prop_string(
      "pls2",
      enum = c("pls2", "simpls"),
      description = "Feature selection algorithm (regression only)."
    ),
    fit = prop_string(
      "simpls",
      enum = c("kernelpls", "widekernelpls", "simpls", "oscorespls"),
      description = "PLS algorithm used for model fitting (regression only)."
    ),
    classifier = prop_string(
      "lda",
      enum = c("lda", "logistic"),
      description = "Classifier fit on the latent components (classification only)."
    ),
    scale_x = prop_boolean(
      TRUE,
      description = "Scale features to unit variance."
    ),
    scale_y = prop_boolean(
      FALSE,
      description = "Scale the outcome to unit variance (regression only)."
    ),
    eps = prop_float(
      1e-4,
      exclusive_min = 0,
      description = "Convergence tolerance (regression only)."
    ),
    maxstep = prop_integer(
      100L,
      min = 1L,
      description = "Maximum number of iterations per component (regression only)."
    ),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    )
  ),
  reporting = list(primary = c("k", "eta")),
  publication = SchemaPublication(
    role = "leaf",
    description = "Sparse Partial Least Squares.",
    order = 5L
  )
) # /rtemis::SPLSHyperparameters


# %% setup_SPLS ----
#' Setup SPLS Hyperparameters
#'
#' Setup hyperparameters for Sparse Partial Least Squares training.
#'
#' Regression is fit with [spls::spls] and classification with
#' [spls::splsda], chosen from the outcome type. Parameters marked
#' "regression only" or "classification only" are passed to the backend that
#' accepts them and ignored by the other.
#'
#' `spls` provides no case weights, so `ifw` cannot be honored: enabling it
#' makes training abort.
#'
#' @param k (Tunable) Integer [1, Inf): Number of latent components.
#' @param eta (Tunable) Numeric [0, 1): Sparsity threshold. Higher values select fewer features.
#' @param kappa (Tunable) Numeric \[0, 0.5\]: Concavity of the surrogate direction vector problem.
#' @param select Character \{"pls2", "simpls"\}: Feature selection algorithm (regression only).
#' @param fit Character \{"kernelpls", "widekernelpls", "simpls", "oscorespls"\}: PLS algorithm used for model fitting (regression only).
#' @param classifier Character \{"lda", "logistic"\}: Classifier fit on the latent components (classification only).
#' @param scale_x Logical: If TRUE, scale features to unit variance.
#' @param scale_y Logical: If TRUE, scale the outcome to unit variance (regression only).
#' @param eps Numeric (0, Inf): Convergence tolerance (regression only).
#' @param maxstep Integer [1, Inf): Maximum number of iterations per component (regression only).
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return SPLSHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' spls_hyperparams <- setup_SPLS(k = 3L, eta = 0.7)
#' spls_hyperparams
setup_SPLS <- function(
  # tunable
  k = 2L,
  eta = 0.5,
  kappa = 0.5,
  # fixed
  select = "pls2",
  fit = "simpls",
  classifier = "lda",
  scale_x = TRUE,
  scale_y = FALSE,
  eps = 1e-4,
  maxstep = 100L,
  ifw = FALSE
) {
  apply_setup_defaults(SPLSHyperparameters)
  k <- clean_posint(k)
  maxstep <- clean_posint(maxstep)
  SPLSHyperparameters(
    k = k,
    eta = eta,
    kappa = kappa,
    select = select,
    fit = fit,
    classifier = classifier,
    scale_x = scale_x,
    scale_y = scale_y,
    eps = eps,
    maxstep = maxstep,
    ifw = ifw
  )
} # /rtemis::setup_SPLS


# %% KNNHyperparameters ----
#' @title KNNHyperparameters
#'
#' @description
#' Hyperparameters subclass for KNN.
#'
#' One class covers both outcome types: `kknn::train.kknn` fits a regression or
#' a classification model depending on the outcome, and every property reaches
#' it in either case.
#'
#' @author EDG
#' @keywords internal
#' @noRd
KNNHyperparameters <- schema_class(
  name = "KNNHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("KNN"),
    k = prop_integer(
      7L,
      min = 1L,
      tunable = TRUE,
      description = "Number of neighbors. Must be less than the number of training cases."
    ),
    kernel = prop_string(
      "optimal",
      enum = c(
        "rectangular",
        "triangular",
        "epanechnikov",
        "biweight",
        "triweight",
        "cos",
        "inv",
        "gaussian",
        "rank",
        "optimal"
      ),
      tunable = TRUE,
      description = "Kernel used to weight neighbors by distance; \"rectangular\" gives unweighted KNN."
    ),
    distance = prop_float(
      2,
      exclusive_min = 0,
      tunable = TRUE,
      description = "Parameter of the Minkowski distance: 1 is Manhattan, 2 is Euclidean."
    ),
    scale = prop_boolean(
      TRUE,
      description = "Scale features to unit variance before computing distances."
    ),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    )
  ),
  reporting = list(primary = c("k", "kernel", "distance")),
  publication = SchemaPublication(
    role = "leaf",
    description = "k-Nearest Neighbors (kknn).",
    order = 19L
  )
) # /rtemis::KNNHyperparameters


# %% setup_KNN ----
#' Setup KNN Hyperparameters
#'
#' Setup hyperparameters for k-Nearest Neighbors training.
#'
#' Both outcome types are fit with [kknn::train.kknn], which selects between
#' regression and classification from the outcome. Factors are one-hot encoded
#' by rtemis first, as an algorithm-internal preprocessor that is re-applied at
#' predict time: the backend's own factor handling resolves a contrast function
#' off the search path, which is not reachable when `kknn` is loaded but not
#' attached, as a suggested package is.
#'
#' `kknn` provides no case weights, so `ifw` cannot be honored: enabling it
#' makes training abort.
#'
#' @param k (Tunable) Integer [1, Inf): Number of neighbors. Must be less than the number of training cases.
#' @param kernel (Tunable) Character \{"rectangular", "triangular", "epanechnikov", "biweight", "triweight", "cos", "inv", "gaussian", "rank", "optimal"\}: Kernel used to weight neighbors by distance.
#' @param distance (Tunable) Numeric (0, Inf): Parameter of the Minkowski distance.
#' @param scale Logical: If TRUE, scale features to unit variance before computing distances.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return KNNHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' knn_hyperparams <- setup_KNN(k = 11L, kernel = "rectangular")
#' knn_hyperparams
setup_KNN <- function(
  # tunable
  k = 7L,
  kernel = "optimal",
  distance = 2,
  # fixed
  scale = TRUE,
  ifw = FALSE
) {
  apply_setup_defaults(KNNHyperparameters)
  k <- clean_posint(k)
  KNNHyperparameters(
    k = k,
    kernel = kernel,
    distance = distance,
    scale = scale,
    ifw = ifw
  )
} # /rtemis::setup_KNN


# %% BARTHyperparameters ----
#' @title BARTHyperparameters
#'
#' @description
#' Hyperparameters subclass for Bayesian Additive Regression Trees.
#'
#' One class covers both outcome types: a continuous outcome is sampled with an
#' identity link and a binary outcome with the link named by `link`, which is
#' therefore the only classification-only property.
#'
#' @author EDG
#' @keywords internal
#' @noRd
BARTHyperparameters <- schema_class(
  name = "BARTHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("BART"),
    num_trees = prop_integer(
      200L,
      min = 1L,
      tunable = TRUE,
      description = "Number of trees in the mean forest."
    ),
    alpha = prop_float(
      0.95,
      exclusive_min = 0,
      exclusive_max = 1,
      tunable = TRUE,
      description = "Base of the tree split prior alpha * (1 + depth)^-beta."
    ),
    beta = prop_float(
      2,
      min = 0,
      tunable = TRUE,
      description = "Depth penalty exponent of the tree split prior alpha * (1 + depth)^-beta."
    ),
    min_samples_leaf = prop_integer(
      5L,
      min = 1L,
      tunable = TRUE,
      data_bound = "n_cases",
      description = "Minimum number of training cases in a leaf."
    ),
    max_depth = prop_integer(
      10L,
      min = 1L,
      nullable = TRUE,
      tunable = TRUE,
      description = "Maximum depth of any tree. Unset imposes no limit."
    ),
    num_features_subsample = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      tunable = TRUE,
      data_bound = "n_features",
      description = "Number of features subsampled when growing each tree. Unset uses every feature."
    ),
    variance_forest_num_trees = prop_integer(
      0L,
      min = 0L,
      tunable = TRUE,
      description = "Number of trees in the conditional variance forest. 0 fits a homoskedastic model."
    ),
    num_gfr = prop_integer(
      5L,
      min = 0L,
      description = "Number of grow-from-root warm-start iterations."
    ),
    num_burnin = prop_integer(
      0L,
      min = 0L,
      description = "Number of burn-in MCMC iterations."
    ),
    num_mcmc = prop_integer(
      100L,
      min = 1L,
      description = "Number of retained MCMC iterations per chain."
    ),
    num_chains = prop_integer(
      1L,
      min = 1L,
      description = "Number of independent MCMC chains. Cannot exceed num_gfr unless num_gfr is 0."
    ),
    keep_every = prop_integer(
      1L,
      min = 1L,
      description = "Thinning interval: retain one MCMC sample in every keep_every."
    ),
    cutpoint_grid_size = prop_integer(
      100L,
      min = 1L,
      description = "Maximum number of candidate cutpoints considered by the grow-from-root algorithm."
    ),
    standardize = prop_boolean(
      TRUE,
      description = "Center and scale the outcome before sampling."
    ),
    link = prop_string(
      "probit",
      enum = c("probit", "cloglog"),
      description = "Link function of the binary outcome model (classification only). \"cloglog\" cannot be combined with case weights."
    ),
    seed = prop_integer(
      NULL,
      nullable = TRUE,
      description = "Random seed for the sampler. Unset leaves the sampler seeded by the system."
    ),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    )
  ),
  rules = list(CompareFields(
    id = "bart.initial-ensembles",
    left = "num_chains",
    right = "num_gfr",
    conditions = list(SchemaPredicate(property = "num_gfr", minimum = 1)),
    message = "num_chains cannot exceed num_gfr when num_gfr is greater than 0."
  )),
  reporting = list(
    primary = c(
      "num_trees",
      "alpha",
      "beta",
      "num_gfr",
      "num_burnin",
      "num_mcmc",
      "num_chains",
      "max_depth",
      "min_samples_leaf"
    )
  ),
  publication = SchemaPublication(
    role = "leaf",
    description = "Bayesian Additive Regression Trees (stochtree).",
    order = 15L
  )
) # /rtemis::BARTHyperparameters


# %% setup_BART ----
#' Setup BART Hyperparameters
#'
#' Setup hyperparameters for Bayesian Additive Regression Trees training.
#'
#' Both outcome types are fit with [stochtree::bart], which samples a sum-of-trees
#' model by MCMC, optionally warm-started by the grow-from-root algorithm.
#' Regression uses a continuous outcome model, binary classification a discrete
#' one with the link named by `link`. Multiclass classification is not supported.
#'
#' Factors are expanded by the backend, so no encoding is needed beforehand.
#' Case weights scale the residual variance and are honored under the default
#' `link = "probit"`, but `stochtree` rejects them under `"cloglog"`, so that
#' combination makes training abort.
#'
#' Because the fit is a posterior rather than a point estimate, `se()` returns
#' the standard deviation of the retained draws, and `get_varimp()` reports two
#' measures rather than one:
#' - `importance`: the variable inclusion proportion, the share of splitting
#'   rules that use the feature, averaged across draws.
#' - `inclusion_sd`: its standard deviation across draws, separating a feature
#'   the sampler uses consistently from one whose importance rests on a few
#'   draws.
#'
#' `plot_varimp(mod, measure = "inclusion_sd")` plots the second; the first is
#' the default.
#'
#' Inclusion proportions only discriminate when trees compete for splits. At
#' the default `num_trees` each tree is a weak learner and uninformative
#' features still get used, so the proportions flatten towards `1/n_features`;
#' refit with a small ensemble (`num_trees = 10L` to `20L`) when the goal is
#' variable selection rather than prediction.
#'
#' @param num_trees (Tunable) Integer [1, Inf): Number of trees in the mean forest.
#' @param alpha (Tunable) Numeric (0, 1): Base of the tree split prior `alpha * (1 + depth)^-beta`.
#' @param beta (Tunable) Numeric [0, Inf): Depth penalty exponent of the tree split prior `alpha * (1 + depth)^-beta`.
#' @param min_samples_leaf (Tunable) Integer [1, Inf): Minimum number of training cases in a leaf.
#' @param max_depth (Tunable) Optional Integer [1, Inf): Maximum depth of any tree. NULL imposes no limit.
#' @param num_features_subsample (Tunable) Optional Integer [1, Inf): Number of features subsampled when growing each tree. NULL uses every feature.
#' @param variance_forest_num_trees (Tunable) Integer [0, Inf): Number of trees in the conditional variance forest. 0 fits a homoskedastic model, any larger value a heteroskedastic one.
#' @param num_gfr Integer [0, Inf): Number of grow-from-root warm-start iterations.
#' @param num_burnin Integer [0, Inf): Number of burn-in MCMC iterations.
#' @param num_mcmc Integer [1, Inf): Number of retained MCMC iterations per chain.
#' @param num_chains Integer [1, Inf): Number of independent MCMC chains. Cannot exceed `num_gfr` unless `num_gfr` is 0.
#' @param keep_every Integer [1, Inf): Thinning interval: retain one MCMC sample in every `keep_every`.
#' @param cutpoint_grid_size Integer [1, Inf): Maximum number of candidate cutpoints considered by the grow-from-root algorithm.
#' @param standardize Logical: If TRUE, center and scale the outcome before sampling.
#' @param link Character \{"probit", "cloglog"\}: Link function of the binary outcome model. Classification only.
#' @param seed Optional Integer: Random seed for the sampler. NULL leaves the sampler seeded by the system.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#'
#' @return BARTHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' bart_hyperparams <- setup_BART(num_trees = 50L, num_mcmc = 200L)
#' bart_hyperparams
setup_BART <- function(
  # tunable
  num_trees = 200L,
  alpha = 0.95,
  beta = 2,
  min_samples_leaf = 5L,
  max_depth = 10L,
  num_features_subsample = NULL,
  variance_forest_num_trees = 0L,
  # fixed
  num_gfr = 5L,
  num_burnin = 0L,
  num_mcmc = 100L,
  num_chains = 1L,
  keep_every = 1L,
  cutpoint_grid_size = 100L,
  standardize = TRUE,
  link = "probit",
  seed = NULL,
  ifw = FALSE
) {
  apply_setup_defaults(BARTHyperparameters)
  num_trees <- clean_posint(num_trees)
  min_samples_leaf <- clean_posint(min_samples_leaf)
  max_depth <- clean_posint(max_depth)
  num_features_subsample <- clean_posint(num_features_subsample)
  variance_forest_num_trees <- clean_int(variance_forest_num_trees)
  num_gfr <- clean_int(num_gfr)
  num_burnin <- clean_int(num_burnin)
  num_mcmc <- clean_posint(num_mcmc)
  num_chains <- clean_posint(num_chains)
  keep_every <- clean_posint(keep_every)
  cutpoint_grid_size <- clean_posint(cutpoint_grid_size)
  seed <- clean_int(seed)
  BARTHyperparameters(
    num_trees = num_trees,
    alpha = alpha,
    beta = beta,
    min_samples_leaf = min_samples_leaf,
    max_depth = max_depth,
    num_features_subsample = num_features_subsample,
    variance_forest_num_trees = variance_forest_num_trees,
    num_gfr = num_gfr,
    num_burnin = num_burnin,
    num_mcmc = num_mcmc,
    num_chains = num_chains,
    keep_every = keep_every,
    cutpoint_grid_size = cutpoint_grid_size,
    standardize = standardize,
    link = link,
    seed = seed,
    ifw = ifw
  )
} # /rtemis::setup_BART


# %% NNLSHyperparameters ----
#' @title NNLSHyperparameters
#'
#' @description
#' Hyperparameters subclass for non-negative least squares.
#'
#' @author EDG
#' @keywords internal
#' @noRd
NNLSHyperparameters <- schema_class(
  name = "NNLSHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("NNLS"),
    normalize = prop_boolean(
      TRUE,
      tunable = TRUE,
      description = "Scale the coefficients to sum to 1, making the fit a convex combination of the predictors."
    ),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    )
  ),
  reporting = list(primary = c("normalize")),
  publication = SchemaPublication(
    role = "leaf",
    description = "Non-negative least squares (nnls).",
    order = 24L
  )
) # /rtemis::NNLSHyperparameters


# %% setup_NNLS ----
#' Setup NNLS Hyperparameters
#'
#' Setup hyperparameters for non-negative least squares.
#'
#' NNLS fits `y ~ Xb` subject to `b >= 0`, with no intercept. It is the
#' default meta learner of the stacked meta learners ([setup_SuperLearner],
#' [setup_ModalityStacking]), where the predictors are the base learners'
#' cross-validated predictions and a non-negative, sum-to-one coefficient vector
#' is the ensemble weighting. With no intercept and a sign constraint, it fits
#' only outcomes in the cone the predictors span.
#'
#' With `normalize = TRUE` the coefficients are scaled to sum to 1, so the fit is
#' a convex combination of the predictors. For classification the outcome is
#' coded 0/1 on the second factor level and the fitted values are read as
#' probabilities of that level; unnormalized coefficients do not guarantee a
#' value in \[0, 1\], so predictions are clamped.
#'
#' Get more information from `nnls::nnls`.
#'
#' @param normalize (Tunable) Logical: If TRUE, scale the coefficients to sum to
#' 1.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in
#' classification.
#'
#' @return NNLSHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' nnls_hyperparams <- setup_NNLS(normalize = FALSE)
#' nnls_hyperparams
setup_NNLS <- function(normalize = TRUE, ifw = FALSE) {
  apply_setup_defaults(NNLSHyperparameters)
  NNLSHyperparameters(normalize = normalize, ifw = ifw)
} # /rtemis::setup_NNLS


# %% AFTHyperparameters ----
# Distributions of a positive time that `survival::survreg()` fits.
AFT_DISTRIBUTIONS <- c("weibull", "exponential", "lognormal", "loglogistic")

#' @title AFTHyperparameters
#'
#' @description
#' Hyperparameters subclass for the parametric accelerated failure time model.
#'
#' @author EDG
#' @keywords internal
#' @noRd
AFTHyperparameters <- schema_class(
  name = "AFTHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("AFT"),
    distribution = prop_string(
      "weibull",
      enum = AFT_DISTRIBUTIONS,
      tunable = TRUE,
      description = "Distribution of the time to event given the predictors."
    )
  ),
  reporting = list(primary = "distribution"),
  publication = SchemaPublication(
    role = "leaf",
    description = "Accelerated failure time model.",
    order = 28L
  )
) # /rtemis::AFTHyperparameters


# %% setup_AFT ----
#' Setup AFT Hyperparameters
#'
#' Setup hyperparameters for training a parametric accelerated failure time
#' model with [survival::survreg].
#'
#' @details
#' The model is linear in the logarithm of time: each predictor multiplies the
#' time to event by a constant factor. It supports survival outcomes only (see
#' [set_survival_outcome]).
#'
#' An AFT model predicts the time to event itself, in the unit of the outcome.
#' Its survival curve is a formula in time and extends past the follow-up of the
#' training set. A median time later than the last observed time is an
#' extrapolation that rests on `distribution`.
#'
#' The distributions differ in the shape of the hazard. It is constant for
#' "exponential"; rises or falls steadily for "weibull"; and can rise and then
#' fall for "lognormal" and "loglogistic".
#'
#' @param distribution (Tunable) Character \{"weibull", "exponential", "lognormal", "loglogistic"\}: Distribution of the time to event given the predictors.
#'
#' @return AFTHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' aft_hyperparams <- setup_AFT(distribution = "lognormal")
#' aft_hyperparams
setup_AFT <- function(distribution = "weibull") {
  apply_setup_defaults(AFTHyperparameters)
  AFTHyperparameters(distribution = distribution)
} # /rtemis::setup_AFT


# %% XGBoostHyperparameters ----
#' XGBoostHyperparameters
#'
#' @description
#' Hyperparameters subclass for XGBoost.
#'
#' @author EDG
#' @keywords internal
#' @noRd
XGBoostHyperparameters <- schema_class(
  name = "XGBoostHyperparameters",
  parent = Hyperparameters,
  properties = list(
    algorithm = prop_algorithm("XGBoost"),
    max_nrounds = prop_integer(
      1000L,
      min = 1L,
      description = "Maximum number of boosting rounds when tuning nrounds by early stopping."
    ),
    force_nrounds = prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      description = "Train exactly this many boosting rounds, without early stopping; disables the search for nrounds. Unset selects nrounds during tuning, up to max_nrounds, by early stopping on the validation cases of each tuning fit."
    ),
    early_stopping_rounds = prop_integer(
      10L,
      min = 1L,
      description = "Number of rounds without improvement on the validation cases that stops a tuning fit selecting nrounds. A fit with nrounds set trains every round."
    ),
    learning_rate = prop_float(
      0.1,
      exclusive_min = 0,
      max = 1,
      tunable = TRUE,
      description = "Learning rate."
    ),
    max_depth = prop_integer(
      6L,
      min = 0L,
      tunable = TRUE,
      description = "Maximum tree depth. 0 = no limit."
    ),
    max_leaves = prop_integer(
      0L,
      min = 0L,
      tunable = TRUE,
      description = "Maximum number of leaves in one tree. 0 = no limit."
    ),
    min_child_weight = prop_float(
      1,
      min = 0,
      tunable = TRUE,
      description = "Minimum sum of case weights in a leaf, each case weighted by the second derivative of its loss."
    ),
    min_split_loss = prop_float(
      0,
      min = 0,
      tunable = TRUE,
      description = "Minimum loss reduction a split must produce for the split to be made."
    ),
    reg_lambda = prop_float(
      1,
      min = 0,
      tunable = TRUE,
      description = "L2 regularization of the leaf values."
    ),
    reg_alpha = prop_float(
      0,
      min = 0,
      tunable = TRUE,
      description = "L1 regularization of the leaf values."
    ),
    subsample = prop_float(
      1,
      exclusive_min = 0,
      max = 1,
      tunable = TRUE,
      description = "Fraction of cases sampled per boosting round."
    ),
    colsample_bytree = prop_float(
      1,
      exclusive_min = 0,
      max = 1,
      tunable = TRUE,
      description = "Fraction of features sampled per tree."
    ),
    colsample_bylevel = prop_float(
      1,
      exclusive_min = 0,
      max = 1,
      tunable = TRUE,
      description = "Fraction of the tree's features sampled at each depth."
    ),
    colsample_bynode = prop_float(
      1,
      exclusive_min = 0,
      max = 1,
      tunable = TRUE,
      description = "Fraction of the depth's features sampled at each split."
    ),
    grow_policy = prop_string(
      "depthwise",
      enum = c("depthwise", "lossguide"),
      tunable = TRUE,
      description = "Order in which nodes are split: 'depthwise' splits the nodes nearest the root first, 'lossguide' the nodes with the highest loss reduction."
    ),
    tree_method = prop_string(
      "hist",
      enum = c("hist", "approx"),
      description = "How candidate splits are found: 'hist' bins each feature once, 'approx' bins again at each round."
    ),
    max_bin = prop_integer(
      256L,
      min = 2L,
      tunable = TRUE,
      description = "Maximum number of bins a feature is discretized into."
    ),
    monotone_constraints = prop_integer(
      NULL,
      min = -1L,
      max = 1L,
      nullable = TRUE,
      vector = TRUE,
      data_bound = "n_features",
      description = "Per-feature monotonicity: 1 increasing, -1 decreasing, 0 unconstrained. Unset constrains no feature."
    ),
    ifw = prop_boolean(
      FALSE,
      tunable = TRUE,
      description = "Inverse Frequency Weighting in classification."
    ),
    objective = prop_string(
      NULL,
      enum = c(
        "reg:squarederror",
        "reg:absoluteerror",
        "reg:pseudohubererror",
        "reg:gamma",
        "reg:tweedie",
        "count:poisson",
        "binary:logistic",
        "multi:softprob",
        "survival:aft"
      ),
      nullable = TRUE,
      default_on_null = TRUE,
      description = "XGBoost objective. Unset sets it from the outcome type."
    ),
    aft_loss_distribution = prop_string(
      "normal",
      enum = c("normal", "logistic", "extreme"),
      tunable = TRUE,
      description = "Distribution of the error of the logarithm of time, for a survival outcome: 'normal' makes time log-normal, 'logistic' log-logistic, and 'extreme' Weibull."
    ),
    aft_loss_distribution_scale = prop_float(
      1,
      exclusive_min = 0,
      tunable = TRUE,
      description = "Scale of the error of the logarithm of time, for a survival outcome. It sets how widely the times of cases with the same predictors are spread, and is not estimated by the fit."
    ),
    # Derived: force_nrounds if set, otherwise determined by early stopping
    # during tuning.
    nrounds = prop_state(prop_integer(
      NULL,
      min = 1L,
      nullable = TRUE,
      tune_on_null = TRUE,
      description = "Resolved number of boosting rounds. Unset lets early stopping determine it during tuning."
    )),
    # Run state: best iteration, written by the Tuner.
    best_iter = prop_state(prop_float(
      NULL,
      min = 0,
      nullable = TRUE,
      description = "Best iteration found by early stopping."
    ))
  ),
  reporting = list(
    primary = c(
      "learning_rate",
      "max_depth",
      "min_child_weight",
      "subsample",
      "colsample_bytree",
      "reg_lambda",
      "reg_alpha"
    )
  ),
  publication = SchemaPublication(
    role = "leaf",
    description = "XGBoost gradient boosting.",
    order = 29L
  )
) # /rtemis::XGBoostHyperparameters

method(update, XGBoostHyperparameters) <- function(
  object,
  hyperparameters,
  tuned = NULL,
  ...
) {
  object <- .update_hyperparameters(object, hyperparameters, tuned)
  if (is.null(object@nrounds) && !is.null(object@force_nrounds)) {
    object@nrounds <- object@force_nrounds
  }
  object
} # /update.XGBoostHyperparameters


# %% setup_XGBoost ----
#' Setup XGBoost Hyperparameters
#'
#' Setup hyperparameters for gradient boosting of trees with
#' [xgboost::xgb.train].
#'
#' @details
#' XGBoost fits classification, regression, and survival outcomes. `nrounds` is
#' selected by early stopping during tuning, up to `max_nrounds`, unless
#' `force_nrounds` is set.
#'
#' For a survival outcome (see [set_survival_outcome]), the model is an
#' accelerated failure time model: the trees predict the logarithm of time, and
#' a case's survival curve is the distribution `aft_loss_distribution` around
#' that prediction. It therefore predicts the time to event itself, in the unit
#' of the outcome. `aft_loss_distribution_scale` sets the width of the
#' distribution. XGBoost does not estimate it, so survival probabilities depend
#' on the value given; tune it, as in the example.
#'
#' Factor predictors are split as categories, and missing values are allowed. A
#' level absent from the training set is predicted as a further category, which
#' no split was fitted on.
#'
#' @param max_nrounds Integer [1, Inf): Maximum number of boosting rounds.
#' @param force_nrounds Optional Integer [1, Inf): Train exactly this many boosting rounds, without early stopping, also when `dat_validation` is passed to [train()]. NULL selects `nrounds` during tuning, up to `max_nrounds`, by early stopping on the validation cases of each tuning fit.
#' @param early_stopping_rounds Integer [1, Inf): Number of rounds without improvement on the validation cases that stops a tuning fit selecting `nrounds`. A fit with `nrounds` set, from `force_nrounds` or from tuning, trains every round.
#' @param learning_rate (Tunable) Numeric (0, 1]: Learning rate.
#' @param max_depth (Tunable) Integer [0, Inf): Maximum tree depth. 0 = no limit.
#' @param max_leaves (Tunable) Integer [0, Inf): Maximum number of leaves in one tree. 0 = no limit.
#' @param min_child_weight (Tunable) Numeric [0, Inf): Minimum sum of case weights in a leaf, each case weighted by the second derivative of its loss.
#' @param min_split_loss (Tunable) Numeric [0, Inf): Minimum loss reduction a split must produce for the split to be made.
#' @param reg_lambda (Tunable) Numeric [0, Inf): L2 regularization of the leaf values.
#' @param reg_alpha (Tunable) Numeric [0, Inf): L1 regularization of the leaf values.
#' @param subsample (Tunable) Numeric (0, 1]: Fraction of cases sampled per boosting round.
#' @param colsample_bytree (Tunable) Numeric (0, 1]: Fraction of features sampled per tree.
#' @param colsample_bylevel (Tunable) Numeric (0, 1]: Fraction of the tree's features sampled at each depth.
#' @param colsample_bynode (Tunable) Numeric (0, 1]: Fraction of the depth's features sampled at each split.
#' @param grow_policy (Tunable) Character \{"depthwise", "lossguide"\}: Order in which nodes are split: the nodes nearest the root first, or the nodes with the highest loss reduction.
#' @param tree_method Character \{"hist", "approx"\}: How candidate splits are found: "hist" bins each feature once, "approx" bins again at each round.
#' @param max_bin (Tunable) Integer [2, Inf): Maximum number of bins a feature is discretized into.
#' @param monotone_constraints Optional Integer \[-1, 1\] vector: Per-feature monotonicity: 1 increasing, -1 decreasing, 0 unconstrained. One value per feature. NULL constrains no feature.
#' @param ifw (Tunable) Logical: If TRUE, use Inverse Frequency Weighting in classification.
#' @param objective Optional Character \{"reg:squarederror", "reg:absoluteerror", "reg:pseudohubererror", "reg:gamma", "reg:tweedie", "count:poisson", "binary:logistic", "multi:softprob", "survival:aft"\}: XGBoost objective. NULL sets it from the outcome type.
#' @param aft_loss_distribution (Tunable) Character \{"normal", "logistic", "extreme"\}: Distribution of the error of the logarithm of time, for a survival outcome. "normal" makes time log-normal, "logistic" log-logistic, and "extreme" Weibull.
#' @param aft_loss_distribution_scale (Tunable) Numeric (0, Inf): Scale of the error of the logarithm of time, for a survival outcome.
#'
#' @return XGBoostHyperparameters object.
#'
#' @author EDG
#' @export
#' @examples
#' xgboost_hyperparams <- setup_XGBoost(
#'   learning_rate = tune_over(0.05, 0.1),
#'   max_depth = 4L
#' )
#' xgboost_hyperparams
#' # Survival: tune the scale of the time distribution.
#' setup_XGBoost(
#'   aft_loss_distribution_scale = tune_over(0.5, 1, 1.5)
#' )
setup_XGBoost <- function(
  max_nrounds = 1000L,
  force_nrounds = NULL,
  early_stopping_rounds = 10L,
  learning_rate = 0.1,
  max_depth = 6L,
  max_leaves = 0L,
  min_child_weight = 1,
  min_split_loss = 0,
  reg_lambda = 1,
  reg_alpha = 0,
  subsample = 1,
  colsample_bytree = 1,
  colsample_bylevel = 1,
  colsample_bynode = 1,
  grow_policy = "depthwise",
  tree_method = "hist",
  max_bin = 256L,
  monotone_constraints = NULL,
  ifw = FALSE,
  objective = NULL,
  aft_loss_distribution = "normal",
  aft_loss_distribution_scale = 1
) {
  apply_setup_defaults(XGBoostHyperparameters)
  force_nrounds <- clean_posint(force_nrounds)
  XGBoostHyperparameters(
    max_nrounds = clean_posint(max_nrounds),
    force_nrounds = force_nrounds,
    early_stopping_rounds = clean_posint(early_stopping_rounds),
    learning_rate = learning_rate,
    max_depth = clean_int(max_depth),
    max_leaves = clean_int(max_leaves),
    min_child_weight = min_child_weight,
    min_split_loss = min_split_loss,
    reg_lambda = reg_lambda,
    reg_alpha = reg_alpha,
    subsample = subsample,
    colsample_bytree = colsample_bytree,
    colsample_bylevel = colsample_bylevel,
    colsample_bynode = colsample_bynode,
    grow_policy = grow_policy,
    tree_method = tree_method,
    max_bin = clean_posint(max_bin),
    monotone_constraints = monotone_constraints,
    ifw = ifw,
    objective = objective,
    aft_loss_distribution = aft_loss_distribution,
    aft_loss_distribution_scale = aft_loss_distribution_scale,
    nrounds = force_nrounds
  )
} # /rtemis::setup_XGBoost


# %% .list_to_Hyperparameters ----
#' Convert a list to a Hyperparameters object
#'
#' Internal function used by `rtemis.server` to reconstruct a `Hyperparameters`
#' object from a wire-format list. Not intended for direct use by end users.
#'
#' @param x Named list: `algorithm` (Character: algorithm name, e.g. `"GLM"`,
#'   `"Ranger"`) plus, as its siblings, the hyperparameter name-value pairs
#'   passed to the corresponding `setup_<algorithm>()` function. A list holding
#'   only `algorithm` is that algorithm with every default.
#'
#' @return A `Hyperparameters` object as returned by `setup_<algorithm>()`.
#'
#' @author EDG
#' @keywords internal
#' @export
#' @examples
#' .list_to_Hyperparameters(list(algorithm = "GLMNET", alpha = 1))
.list_to_Hyperparameters <- function(x) {
  algorithm <- x[["algorithm"]]
  if (is.null(algorithm)) {
    rtemis.core::abort(
      "`algorithm` is required to build a Hyperparameters object.",
      class = c("rtemis_null_input", "rtemis_input_error")
    )
  }
  fn <- paste0("setup_", algorithm)
  if (!exists(fn, mode = "function")) {
    # The published enum lists canonical names only; the message names a case
    # mismatch.
    canonical <- supervised_algorithms[["name"]][
      tolower(algorithm) == tolower(supervised_algorithms[["name"]])
    ]
    rtemis.core::abort(
      "Invalid algorithm: ",
      algorithm,
      if (length(canonical) == 1L) {
        paste0(". Did you mean \"", canonical, "\"?")
      } else {
        "."
      },
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  label <- paste(algorithm, "hyperparameter")
  check_no_settings_key(x, "hyperparameters", "algorithm", label)
  settings <- .drop_meta_keys(x)
  settings[["algorithm"]] <- NULL
  check_wire_keys(settings, names(formals(get(fn))), label)
  do.call(fn, from_wire(settings, get(paste0(algorithm, "Hyperparameters"))))
} # /rtemis::.list_to_Hyperparameters

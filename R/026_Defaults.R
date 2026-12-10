# 026_Defaults.R
# ::rtemis::
# 2026- EDG rtemis.org

# %% prop_default ----
#' Attach an input policy to a factory property
#' @param property S7 property: Factory-built property.
#' @param policy DefaultPolicy: Input resolution policy.
#' @return S7 property retaining its declaration default and validation.
#' @keywords internal
#' @noRd
prop_default <- function(property, policy) {
  check_is_S7(policy, DefaultPolicy)
  fields <- get_spec_fields(property)
  if (is.null(fields)) {
    rtemis.core::abort(
      "Default policies require a factory property.",
      class = "rtemis_schema_error"
    )
  }
  fields[["default_policy"]] <- props(policy)
  spec_object(fields)
  property[["spec"]] <- fields
  property
}


# Policies of the classes bound in this namespace, by class name. Each load of
# the package creates a new namespace and so a new, empty cache.
.default_policy_cache <- new.env(parent = emptyenv())


# %% class_default_policies ----
#' Read inherited input policies without constructing an instance
#'
#' The policies of a class are a function of its declaration. They are computed
#' once for each class bound in the package namespace, and on every call for
#' any other class, such as a class defined at run time.
#'
#' @param cls S7 class: Class to inspect.
#' @return Named list of DefaultPolicy objects.
#' @keywords internal
#' @noRd
class_default_policies <- function(cls) {
  artifact_policies <- class_metadata(cls, "artifact_policies")
  if (!is.null(artifact_policies)) {
    return(artifact_policies)
  }
  # The binding test compares by reference first, so it costs nothing for the
  # namespace's own class object.
  bound <- identical(get0(cls@name, envir = topenv(), inherits = FALSE), cls)
  if (bound && !is.null(.default_policy_cache[[cls@name]])) {
    return(.default_policy_cache[[cls@name]])
  }
  out <- compute_class_default_policies(cls)
  if (bound) {
    .default_policy_cache[[cls@name]] <- out
  }
  out
}


# %% compute_class_default_policies ----
#' Derive a class's input policies from its declaration
#' @param cls S7 class: Class to inspect.
#' @return Named list of DefaultPolicy objects.
#' @keywords internal
#' @noRd
compute_class_default_policies <- function(cls) {
  artifact_kind <- class_metadata(cls, "artifact_schema")[["x-rtemis"]][[
    "publication"
  ]][["kind"]]
  if (!is.null(artifact_kind) && artifact_kind %in% c("report", "component")) {
    return(list())
  }
  out <- list()
  for (nm in names(cls@properties)) {
    property <- cls@properties[[nm]]
    fields <- get_spec_fields(property)
    if (is.null(fields) || !prop_role(property) %in% "config") {
      next
    }
    policy <- fields[["default_policy"]]
    if (!is.null(policy) && !S7_inherits(policy, DefaultPolicy)) {
      policy <- do.call(DefaultPolicy, policy)
    }
    if (is.null(policy)) {
      policy <- if (fields[["default_on_null"]] || fields[["tune_on_null"]]) {
        DefaultPolicy(
          kind = "runtime",
          on_null = TRUE,
          requires = if (fields[["tune_on_null"]]) "tuning" else "task",
          reason = if (fields[["tune_on_null"]]) {
            "Resolved by tuning."
          } else {
            "Resolved from the task."
          }
        )
      } else if (fields[["default_present"]]) {
        DefaultPolicy(kind = "declaration")
      } else {
        DefaultPolicy(kind = "none")
      }
    }
    out[[nm]] <- policy
  }
  for (ancestor in c(rev(schema_class_ancestors(cls)), list(cls))) {
    overrides <- class_metadata(ancestor, "defaults")
    for (nm in names(overrides)) {
      out[[nm]] <- do.call(DefaultPolicy, overrides[[nm]])
    }
  }
  for (nm in names(out)) {
    policy <- out[[nm]]
    if (policy@kind == "expression") {
      deps <- default_expression_dependencies(policy@expression)
      if (any(!deps %in% names(cls@properties))) {
        rtemis.core::abort(
          cls@name,
          "@",
          nm,
          " default references an unknown property.",
          class = "rtemis_schema_error"
        )
      }
    }
  }
  out
}


# %% default_wire_value ----
#' Serialize a declared value with its exact property shape
#' @param value ANY: Declared or resolved value.
#' @param fields Optional List: Property specification fields.
#' @return JSON-ready value.
#' @keywords internal
#' @noRd
default_wire_value <- function(value, fields = NULL) {
  if (is.null(value)) {
    return(NULL)
  }
  if (is.language(value) || is.function(value) || is.environment(value)) {
    rtemis.core::abort(
      "Defaults must be declared values or typed policies, not executable R expressions.",
      class = "rtemis_schema_error"
    )
  }
  if (is_candidates(value) && !is.null(fields)) {
    return(lapply(wire_value(value, list(spec = fields)), default_wire_value))
  }
  if (!is.null(fields[["schema_choices"]])) {
    return(schema_choice_wire(value, fields))
  }
  if (S7_inherits(value)) {
    cls <- S7_class(value)
    base <- family_base(cls)
    nms <- if (!is.null(class_metadata(cls, "artifact_schema"))) {
      names(Filter(
        function(p) {
          prop_serialized(p) || isTRUE(get_spec_fields(p)[["constant"]])
        },
        cls@properties
      ))
    } else if (is.null(base)) {
      names(Filter(prop_serialized, cls@properties))
    } else {
      unique(c(
        schema_publication(base)@discriminator,
        family_shared_names(base),
        names(Filter(
          prop_serialized,
          cls@properties[own_prop_names(cls, base)]
        ))
      ))
    }
    nms <- artifact_present_names(value, nms)
    out <- lapply(nms, function(nm) {
      default_wire_value(prop(value, nm), get_spec_fields(cls@properties[[nm]]))
    })
    names(out) <- nms
    return(out)
  }
  if (is.atomic(value) && anyNA(value)) {
    rtemis.core::abort(
      "Default literals cannot contain missing values.",
      class = "rtemis_schema_error"
    )
  }
  if (is.numeric(value) && any(!is.finite(value))) {
    rtemis.core::abort(
      "Default literals must contain finite numbers.",
      class = "rtemis_schema_error"
    )
  }
  if (!is.null(fields)) {
    value <- wire_value(value, list(spec = fields))
  }
  if (is.list(value)) {
    value <- lapply(value, default_wire_value)
  }
  if (
    is.list(value) &&
      length(value) == 0L &&
      (!is.null(fields) &&
        (fields[["container"]] %in%
          c("map", "struct") ||
          (fields[["container"]] == "none" && fields[["type"]] == "object")))
  ) {
    names(value) <- character()
  }
  value
}


# %% default_pointer ----
#' Escape a JSON Pointer segment
#' @param name Character: Segment.
#' @return Character.
#' @keywords internal
#' @noRd
default_pointer <- function(name) {
  gsub("/", "~1", gsub("~", "~0", name, fixed = TRUE), fixed = TRUE)
}


# %% schema_child_pointer ----
#' Find a schema node's path within its parent
#' @param schema,child List: Parent and child schema nodes.
#' @param path Character: Current JSON Pointer.
#' @return Character path or NULL.
#' @keywords internal
#' @noRd
schema_child_pointer <- function(schema, child, path = "") {
  if (identical(schema, child)) {
    return(path)
  }
  if (!is.list(schema)) {
    return(NULL)
  }
  for (i in seq_along(schema)) {
    key <- if (is.null(names(schema))) {
      as.character(i - 1L)
    } else {
      default_pointer(names(schema)[[i]])
    }
    found <- schema_child_pointer(schema[[i]], child, paste0(path, "/", key))
    if (!is.null(found)) return(found)
  }
  NULL
}


# %% default_declarations ----
#' Export every default in a property specification tree
#' @param spec PropertySpec: Source declaration.
#' @param schema List: Generated property schema.
#' @param path Character: Schema JSON Pointer.
#' @return Named list of default descriptors keyed by schema pointer.
#' @keywords internal
#' @noRd
default_declarations <- function(spec, schema, path) {
  node <- if (spec@default_present) {
    list(
      kind = "literal",
      value = default_wire_value(spec@default, spec_fields(spec))
    )
  } else {
    list(kind = "none")
  }
  node[["policy"]] <- if (!is.null(spec@default_policy)) {
    policy <- props(spec@default_policy)
    if (identical(policy[["kind"]], "literal")) {
      policy["value"] <- list(default_wire_value(
        policy[["value"]],
        spec_fields(spec)
      ))
    }
    if (!is.null(policy[["requires"]])) {
      policy[["requires"]] <- I(policy[["requires"]])
    }
    policy
  } else {
    NULL
  }
  number_types <- default_number_types(node)
  if (length(number_types)) {
    node[["number_types"]] <- number_types
  }
  out <- stats::setNames(list(node), path)
  if (spec@external) {
    spec@external <- FALSE
    return(c(
      out,
      default_declarations(
        spec,
        schema[["anyOf"]][[1L]],
        paste0(path, "/anyOf/0")
      )
    ))
  }
  if (!is.null(spec@alternatives)) {
    for (i in seq_along(spec@alternatives)) {
      offset <- i + as.integer(spec@nullable)
      out <- c(
        out,
        default_declarations(
          spec@alternatives[[i]],
          schema[["anyOf"]][[offset]],
          paste0(path, "/anyOf/", offset - 1L)
        )
      )
    }
  }
  if (!is.null(spec@items)) {
    child <- schema_element(
      schema,
      spec@container,
      spec@tunable,
      spec@broadcast
    )
    child_path <- schema_child_pointer(schema, child)
    out <- c(
      out,
      default_declarations(spec@items, child, paste0(path, child_path))
    )
  }
  if (!is.null(spec@members)) {
    object <- if (spec@container == "table") schema[["items"]] else schema
    prefix <- if (spec@container == "table") "/items" else ""
    for (nm in names(spec@members)) {
      out <- c(
        out,
        default_declarations(
          spec@members[[nm]],
          object[["properties"]][[nm]],
          paste0(path, prefix, "/properties/", default_pointer(nm))
        )
      )
    }
    if (!is.null(spec@additional_members)) {
      out <- c(
        out,
        default_declarations(
          spec@additional_members,
          object[["additionalProperties"]],
          paste0(path, prefix, "/additionalProperties")
        )
      )
    }
  }
  out
}


# %% default_number_types ----
#' Preserve numeric literal types not specified inside opaque objects
#' @param value ANY: JSON-ready declaration node.
#' @param path Character: JSON Pointer within the node.
#' @return Named list of integer/number tags.
#' @keywords internal
#' @noRd
default_number_types <- function(value, path = "") {
  if (is.numeric(value) && length(value) == 1L && !inherits(value, "AsIs")) {
    return(stats::setNames(
      list(if (is.integer(value)) "integer" else "number"),
      path
    ))
  }
  if (!is.list(value) && !(is.numeric(value) && length(value))) {
    return(list())
  }
  out <- list()
  for (i in seq_along(value)) {
    key <- if (is.null(names(value))) {
      as.character(i - 1L)
    } else {
      default_pointer(names(value)[[i]])
    }
    out <- c(out, default_number_types(value[[i]], paste0(path, "/", key)))
  }
  out
}


# %% restore_default_numbers ----
#' Restore the explicit number types in a declaration node
#' @param node Named list: Decoded default descriptor.
#' @return Named list with numeric literal storage restored.
#' @keywords internal
#' @noRd
restore_default_numbers <- function(node) {
  types <- node[["number_types"]]
  visited <- character()
  restore <- function(value, path = "") {
    if (path %in% names(types)) {
      if (
        !is.numeric(value) ||
          length(value) != 1L ||
          !is.finite(value) ||
          !types[[path]] %in% c("integer", "number")
      ) {
        rtemis.core::abort(
          "Invalid default numeric type at ",
          path,
          ".",
          class = "rtemis_schema_error"
        )
      }
      visited <<- c(visited, path)
      return(
        if (types[[path]] == "integer") clean_int(value) else as.numeric(value)
      )
    }
    if (!is.list(value)) {
      return(value)
    }
    out <- lapply(seq_along(value), function(i) {
      key <- if (is.null(names(value))) {
        as.character(i - 1L)
      } else {
        default_pointer(names(value)[[i]])
      }
      restore(value[[i]], paste0(path, "/", key))
    })
    names(out) <- names(value)
    out
  }
  node[["number_types"]] <- NULL
  out <- restore(node)
  if (!setequal(visited, names(types))) {
    rtemis.core::abort(
      "Default numeric metadata references a missing value.",
      class = "rtemis_schema_error"
    )
  }
  out
}


# %% default_expression_value ----
#' Evaluate the bounded default-expression grammar
#' @param expression List or atomic value: Validated expression.
#' @param values Named list: Resolved sibling values.
#' @return Scalar result. Missing dependencies and candidate domains raise errors.
#' @keywords internal
#' @noRd
default_expression_value <- function(expression, values) {
  if (!is.list(expression)) {
    return(expression)
  }
  op <- names(expression)[[1L]]
  args <- expression[[1L]]
  if (op == "var") {
    if (!args %in% names(values)) {
      rtemis.core::abort(
        "Unresolved default input: ",
        args,
        ".",
        class = "rtemis_defaults_pending"
      )
    }
    value <- values[[args]]
    if (is_candidates(value) || is_wire_candidates(value)) {
      rtemis.core::abort(
        "Default input requires a selected candidate: ",
        args,
        ".",
        class = "rtemis_defaults_pending"
      )
    }
    return(value)
  }
  if (op == "if") {
    condition <- default_expression_value(args[[1L]], values)
    if (!is.logical(condition) || length(condition) != 1L || is.na(condition)) {
      rtemis.core::abort(
        "Default conditions must produce one Boolean.",
        class = "rtemis_schema_error"
      )
    }
    return(default_expression_value(args[[if (condition) 2L else 3L]], values))
  }
  a <- default_expression_value(args[[1L]], values)
  b <- default_expression_value(args[[2L]], values)
  if (op %in% c("===", "!==")) {
    same <- if (is.numeric(a) && is.numeric(b)) {
      identical(as.numeric(a), as.numeric(b))
    } else {
      identical(a, b)
    }
    return(if (op == "===") same else !same)
  }
  if (!is.numeric(a) || length(a) != 1L || !is.numeric(b) || length(b) != 1L) {
    rtemis.core::abort(
      "Default arithmetic requires numeric scalars.",
      class = "rtemis_schema_error"
    )
  }
  switch(
    op,
    ">" = a > b,
    "<" = a < b,
    ">=" = a >= b,
    "<=" = a <= b,
    "+" = a + b,
    "-" = a - b,
    "*" = a * b,
    "/" = a / b
  )
}


# %% resolve_class_defaults ----
#' Resolve class-owned input policies
#' @param cls S7 class: Configuration class.
#' @param values Named list: Authored values, preserving explicit NULL keys.
#' @param context Optional List: Explicit runtime values keyed by property name.
#' @return List with values, origins, and pending requirements.
#' @keywords internal
#' @noRd
resolve_class_defaults <- function(cls, values, context = NULL) {
  publication <- schema_publication(cls)
  if (!is.null(publication) && publication@kind %in% c("report", "component")) {
    return(list(values = values, origins = list(), pending = list()))
  }
  policies <- class_default_policies(cls)
  origins <- stats::setNames(
    as.list(rep("user", length(values))),
    names(values)
  )
  pending <- list()
  active <- character()
  done <- character()
  resolve <- function(nm) {
    if (nm %in% done) {
      return(invisible(NULL))
    }
    if (nm %in% active) {
      rtemis.core::abort(
        "Cyclic default dependency at ",
        cls@name,
        "@",
        nm,
        ".",
        class = "rtemis_schema_error"
      )
    }
    policy <- policies[[nm]]
    if (is.null(policy)) {
      return(invisible(NULL))
    }
    if (nm %in% names(values) && !(policy@on_null && is.null(values[[nm]]))) {
      return(invisible(NULL))
    }
    active <<- c(active, nm)
    on.exit({
      active <<- setdiff(active, nm)
      done <<- c(done, nm)
    })
    fields <- get_spec_fields(cls@properties[[nm]])
    if (policy@kind == "none") {
      return(invisible(NULL))
    }
    value <- switch(
      policy@kind,
      declaration = fields[["default"]],
      literal = policy@value,
      expression = {
        deps <- default_expression_dependencies(policy@expression)
        for (dep in deps) {
          resolve(dep)
        }
        if (
          any(deps %in% names(pending)) ||
            any(!deps %in% names(values)) ||
            any(vapply(
              values[intersect(deps, names(values))],
              function(value) is_candidates(value) || is_wire_candidates(value),
              logical(1L)
            ))
        ) {
          pending[[nm]] <<- list(
            requires = deps,
            reason = "Default inputs need resolution or a selected candidate."
          )
          return(invisible(NULL))
        }
        tryCatch(
          default_expression_value(policy@expression, values),
          rtemis_defaults_pending = function(e) {
            pending[[nm]] <<- list(
              requires = deps,
              reason = conditionMessage(e)
            )
            NULL
          }
        )
      },
      runtime = {
        if (!nm %in% names(context)) {
          pending[[nm]] <<- list(
            requires = policy@requires,
            reason = policy@reason
          )
          return(invisible(NULL))
        }
        context[[nm]]
      }
    )
    if (nm %in% names(pending)) {
      return(invisible(NULL))
    }
    if (!is.null(fields) && is.null(fields[["target_class"]])) {
      if (
        fields[["type"]] == "integer" &&
          is.numeric(value) &&
          !is_candidates(value)
      ) {
        value <- clean_int(value)
      }
      problem <- validate_with_spec(value, fields)
      if (!is.null(problem)) {
        rtemis.core::abort(
          cls@name,
          "@",
          nm,
          " default ",
          problem,
          class = "rtemis_schema_error"
        )
      }
    }
    values[nm] <<- list(value)
    origins[[nm]] <<- if (policy@kind %in% c("expression", "runtime")) {
      "derived"
    } else {
      "default"
    }
    invisible(NULL)
  }
  for (nm in names(policies)) {
    resolve(nm)
  }
  list(values = values, origins = origins, pending = pending)
}


# %% default_policy_from_wire ----
#' Restore a typed input policy from its property contract
#' @param fields List: JSON-decoded policy fields.
#' @param schema List: Property schema.
#' @param decode_reference Optional Function: Artifact graph reference decoder.
#' @param preserve_reference Logical: Retain literal reference keys for input resolution.
#' @return DefaultPolicy object.
#' @keywords internal
#' @noRd
default_policy_from_wire <- function(
  fields,
  schema,
  decode_reference = NULL,
  preserve_reference = FALSE
) {
  if (!is.null(fields[["requires"]])) {
    fields[["requires"]] <- unlist(fields[["requires"]], use.names = FALSE)
  }
  if (identical(fields[["kind"]], "literal")) {
    if (!"value" %in% names(fields)) {
      rtemis.core::abort(
        "Literal input policy lacks its value.",
        class = "rtemis_schema_error"
      )
    }
    value <- default_from_wire(
      fields[["value"]],
      schema,
      decode_reference
    )
    # A partial reference literal retains omitted keys until nested input
    # resolution. Construction above validates its typed reference values.
    if (
      !preserve_reference || is.null(schema[["x-rtemis"]][["target_class"]])
    ) {
      fields["value"] <- list(value)
    }
  }
  do.call(DefaultPolicy, fields)
}


# %% decode_atomic_cells ----
#' Restore atomic cells without dropping JSON nulls or coercing mixed types
#' @param value Atomic vector or list: Decoded cells.
#' @param type Character: Declared primitive type.
#' @param nullable Logical: Whether an individual cell can be null.
#' @return Atomic vector with cell positions and names retained.
#' @keywords internal
#' @noRd
decode_atomic_cells <- function(value, type, nullable) {
  prototype <- switch(
    type,
    boolean = logical(1L),
    integer = integer(1L),
    number = numeric(1L),
    string = character(1L)
  )
  missing <- switch(
    type,
    boolean = NA,
    integer = NA_integer_,
    number = NA_real_,
    string = NA_character_
  )
  out <- vapply(
    seq_along(value),
    function(i) {
      cell <- value[[i]]
      if (
        is.null(cell) || (is.atomic(cell) && length(cell) == 1L && is.na(cell))
      ) {
        if (!nullable) {
          rtemis.core::abort(
            "Array cells must not be null.",
            class = "rtemis_schema_error"
          )
        }
        return(missing)
      }
      valid <- length(cell) == 1L &&
        switch(
          type,
          boolean = is.logical(cell),
          integer = is.numeric(cell) &&
            !is.na(cell) &&
            is.finite(cell) &&
            cell == trunc(cell),
          number = is.numeric(cell),
          string = is.character(cell)
        )
      if (!isTRUE(valid)) {
        rtemis.core::abort(
          "Array cell has the wrong JSON type.",
          class = "rtemis_schema_error"
        )
      }
      if (type == "integer" && abs(cell) > .Machine[["integer.max"]]) {
        rtemis.core::abort(
          "Integer cell is outside the native integer range.",
          class = "rtemis_schema_error"
        )
      }
      coerce_to_type(cell, type)
    },
    prototype
  )
  names(out) <- names(value)
  out
}


# %% default_from_wire ----
#' Restore a default using its declared wire shape
#' @param value ANY: JSON-decoded value.
#' @param schema List: Property schema.
#' @param decode_reference Optional Function: Artifact graph reference decoder.
#' @return Typed R value.
#' @keywords internal
#' @noRd
default_from_wire <- function(value, schema, decode_reference = NULL) {
  if (is.null(value)) {
    return(NULL)
  }
  ann <- schema[["x-rtemis"]]
  if (isTRUE(ann[["external"]])) {
    if (S7_inherits(value)) {
      return(value)
    }
    if (is.list(value) && "path" %in% names(value)) {
      if (!is.null(decode_reference)) {
        return(decode_reference(value, "rtemis::DataRef"))
      }
      return(.list_to_DataRef(value))
    }
    return(default_from_wire(value, schema[["anyOf"]][[1L]], decode_reference))
  }
  if (identical(ann[["type"]], "union")) {
    matches <- list()
    for (branch in schema[["anyOf"]]) {
      if (identical(branch[["type"]], "null")) {
        next
      }
      branch_type <- branch[["type"]] %||% "object"
      wire_type <- if (is.list(value)) {
        if (is.null(names(value))) "array" else "object"
      } else if (is.character(value)) {
        "string"
      } else if (is.logical(value)) {
        "boolean"
      } else if (is.numeric(value)) {
        c("number", "integer")
      } else {
        "native"
      }
      if (
        !isTRUE(branch[["x-rtemis"]][["external"]]) &&
          !any(wire_type %in% branch_type)
      ) {
        next
      }
      decoded <- tryCatch(
        {
          decoded <- default_from_wire(value, branch, decode_reference)
          problem <- validate_value(
            decoded,
            spec_fields(schema_to_spec(branch))
          )
          if (!is.null(problem)) {
            stop(problem)
          }
          list(value = decoded)
        },
        error = function(e) NULL
      )
      if (!is.null(decoded)) matches <- c(matches, list(decoded))
    }
    if (!length(matches)) {
      rtemis.core::abort(
        "Value must match a declared alternative.",
        class = "rtemis_schema_error"
      )
    }
    return(matches[[1L]][["value"]])
  }
  container <- ann[["container"]] %||% "none"
  target <- ann[["target_class"]]
  if (!is.null(target)) {
    restore <- function(value) {
      if (!is.null(ann[["schema_choices"]])) {
        target <- schema_choice_target(value, ann)
        if (!is.null(decode_reference)) {
          return(decode_reference(value, target))
        }
        return(normalize_default_object(from_wire_object(value, target)))
      }
      if (!is.null(decode_reference)) {
        return(decode_reference(
          value,
          if (
            !is.null(ann[["alternate_class"]]) &&
              ann[["presence_key"]] %in% names(value)
          ) {
            ann[["alternate_class"]]
          } else {
            target
          }
        ))
      }
      normalize_default_object(from_wire_object(value, target))
    }
    if (container == "none") {
      return(restore(value))
    }
    return(lapply(value, restore))
  }
  if (isTRUE(ann[["tunable"]]) && is_wire_candidates(value)) {
    return(HyperparameterCandidates(
      candidates = lapply(value[["candidates"]], function(v) {
        default_from_wire(
          v,
          utils::modifyList(
            schema,
            list(`x-rtemis` = utils::modifyList(ann, list(tunable = FALSE)))
          )
        )
      })
    ))
  }
  if (container == "matrix") {
    if (is.matrix(value)) {
      return(value)
    }
    if (!is.list(value) || !length(value) || !is.null(names(value))) {
      rtemis.core::abort(
        "A matrix requires an array of rows.",
        class = "rtemis_schema_error"
      )
    }
    if (
      !all(vapply(
        value,
        function(row) is.list(row) && is.null(names(row)),
        logical(1L)
      ))
    ) {
      rtemis.core::abort(
        "Matrix rows must be arrays.",
        class = "rtemis_schema_error"
      )
    }
    widths <- lengths(value)
    if (any(widths == 0L) || any(widths != widths[[1L]])) {
      rtemis.core::abort(
        "Matrix rows must have equal positive lengths.",
        class = "rtemis_schema_error"
      )
    }
    cell <- schema[["items"]][["items"]]
    rows <- lapply(value, function(row) {
      decode_atomic_cells(
        row,
        cell[["x-rtemis"]][["type"]] %||% ann[["type"]],
        schema_is_nullable(cell)
      )
    })
    return(do.call(rbind, rows))
  }
  if (container == "factor") {
    return(from_wire_factor(value))
  }
  if (container == "table") {
    columns <- schema[["items"]][["properties"]]
    present <- unique(unlist(lapply(value, names), use.names = FALSE))
    if (length(value) > 0L) {
      columns <- columns[intersect(names(columns), present)]
    }
    undeclared <- setdiff(present, names(columns))
    additional <- schema[["items"]][["additionalProperties"]]
    if (length(undeclared) && !is.list(additional)) {
      rtemis.core::abort(
        "Table has undeclared column(s) ",
        paste0("'", undeclared, "'", collapse = ", "),
        ".",
        class = "rtemis_schema_error"
      )
    }
    for (nm in undeclared) {
      columns[[nm]] <- additional
    }
    out <- lapply(names(columns), function(nm) {
      cells <- lapply(value, function(row) row[[nm]] %||% NA)
      coerce_to_type(
        unlist(cells, use.names = FALSE),
        columns[[nm]][["x-rtemis"]][["type"]]
      )
    })
    names(out) <- names(columns)
    return(as.data.frame(out, stringsAsFactors = FALSE, check.names = FALSE))
  }
  if (container == "struct") {
    undeclared <- setdiff(names(value), names(schema[["properties"]]))
    if (length(undeclared) && !is.list(schema[["additionalProperties"]])) {
      rtemis.core::abort(
        "Object has undeclared field(s) ",
        paste0("'", undeclared, "'", collapse = ", "),
        ".",
        class = "rtemis_schema_error"
      )
    }
    return(stats::setNames(
      lapply(names(value), function(nm) {
        default_from_wire(
          value[[nm]],
          schema[["properties"]][[nm]] %||% schema[["additionalProperties"]],
          decode_reference
        )
      }),
      names(value)
    ))
  }
  if (container == "array" && is.list(value) && !is.null(names(value))) {
    rtemis.core::abort(
      "An array cannot be decoded from a JSON object.",
      class = "rtemis_schema_error"
    )
  }
  child <- schema_element(
    schema,
    container,
    isTRUE(ann[["tunable"]]),
    isTRUE(ann[["broadcast"]])
  )
  child_ann <- child[["x-rtemis"]]
  if (
    container %in%
      c("map", "array") &&
      (child_ann[["container"]] %||% "none") == "none" &&
      (child_ann[["type"]] %||% ann[["type"]]) %in%
        c("boolean", "integer", "number", "string")
  ) {
    out <- decode_atomic_cells(
      value,
      child_ann[["type"]] %||% ann[["type"]],
      schema_is_nullable(child)
    )
    return(if (container == "map") out else unname(out))
  }
  if (container %in% c("map", "array") && !is.null(child[["x-rtemis"]])) {
    value <- lapply(
      value,
      default_from_wire,
      schema = child,
      decode_reference = decode_reference
    )
    child_ann <- child[["x-rtemis"]]
    if (
      (child_ann[["container"]] %||% "none") != "none" ||
        identical(child_ann[["type"]], "object") ||
        !is.null(child_ann[["target_class"]])
    ) {
      return(value)
    }
  }
  if (ann[["type"]] == "object") {
    return(if (length(value) == 0L) list() else value)
  }
  if (container != "none" && is.list(value)) {
    value <- unlist(value, use.names = container == "map")
  }
  valid_type <- switch(
    ann[["type"]],
    boolean = is.logical(value),
    integer = is.numeric(value),
    number = is.numeric(value),
    string = is.character(value)
  )
  if (length(value) && !isTRUE(valid_type)) {
    rtemis.core::abort(
      "Default literal has the wrong JSON type.",
      class = "rtemis_schema_error"
    )
  }
  if (
    ann[["type"]] == "integer" && any(!is.finite(value) | value != trunc(value))
  ) {
    rtemis.core::abort(
      "Integer defaults must be finite whole numbers.",
      class = "rtemis_schema_error"
    )
  }
  nms <- names(value)
  value <- if (length(value) == 0L) {
    switch(
      ann[["type"]],
      boolean = logical(),
      integer = integer(),
      number = numeric(),
      string = character()
    )
  } else {
    coerce_to_type(value, ann[["type"]])
  }
  if (!is.null(nms)) {
    names(value) <- nms
  }
  value
}


# %% normalize_default_object ----
#' Restore numeric storage types in a decoded object default
#' @param value S7 object: Decoded default.
#' @return S7 object with its declared numeric property types.
#' @keywords internal
#' @noRd
normalize_default_object <- function(value) {
  cls <- S7_class(value)
  for (nm in names(cls@properties)) {
    fields <- get_spec_fields(cls@properties[[nm]])
    if (
      is.null(fields) ||
        !prop_serialized(cls@properties[[nm]]) ||
        fields[["constant"]]
    ) {
      next
    }
    item <- prop(value, nm)
    if (S7_inherits(item)) {
      item <- normalize_default_object(item)
    } else if (!is.null(fields[["target_class"]]) && is.list(item)) {
      item <- lapply(item, normalize_default_object)
    } else if (identical(fields[["type"]], "number") && is.integer(item)) {
      storage.mode(item) <- "double"
    }
    if (!identical(item, prop(value, nm))) prop(value, nm) <- item
  }
  value
}


# %% default_catalog_entries ----
#' Derive defaults publication locations from the class catalog
#' @param catalog List: Derived schema catalog.
#' @param base_url Character: Publication base URL.
#' @return Named list keyed by schema ID, with class and relative file path.
#' @keywords internal
#' @noRd
default_catalog_entries <- function(
  catalog,
  base_url = "https://schema.rtemis.org"
) {
  out <- list()
  urls <- schema_reference_urls(catalog, base_url)
  add <- function(cls) {
    id <- unname(urls[[paste0(cls@package, "::", cls@name)]])
    path <- substring(id, nchar(base_url) + 2L)
    out[[id]] <<- list(cls = cls, path = path)
  }
  for (family in catalog[["families"]]) {
    add(family[["base_class"]])
    for (leaf in family[["algorithms"]]) {
      add(leaf[["cls"]])
    }
  }
  for (entry in catalog[["flat_configs"]]) {
    add(entry[["cls"]])
  }
  out[sort(names(out))]
}


# %% apply_setup_defaults ----
#' Prepare setup arguments: integer coercion and declared defaults
#'
#' Two steps, in order. `coerce_setup_integers()` converts each supplied
#' argument of an integer-typed property from whole-number doubles to integer.
#' The class's default policies then resolve the omitted arguments.
#'
#' @param cls S7 class: Class returned by the setup function.
#' @param envir Environment: Setup call frame, before argument normalization.
#' @return NULL, invisibly. Resolved arguments are assigned in the setup frame.
#' @keywords internal
#' @noRd
apply_setup_defaults <- function(cls, envir = parent.frame()) {
  fn <- sys.function(sys.parent())
  nms <- intersect(names(formals(fn)), names(cls@properties))
  supplied <- vapply(
    nms,
    function(nm) !eval(call("missing", as.name(nm)), envir),
    logical(1L)
  )
  values <- lapply(nms[supplied], get, envir = envir, inherits = FALSE)
  names(values) <- nms[supplied]
  values <- coerce_setup_integers(cls, values, envir)
  resolved <- resolve_class_defaults(cls, values)
  policies <- class_default_policies(cls)
  for (nm in intersect(names(resolved[["pending"]]), nms)) {
    if (policies[[nm]]@kind == "expression") {
      rtemis.core::abort(
        cls@name,
        "@",
        nm,
        ": ",
        resolved[["pending"]][[nm]][["reason"]],
        class = "rtemis_defaults_pending"
      )
    }
  }
  for (nm in intersect(names(resolved[["values"]]), nms)) {
    if (identical(resolved[["origins"]][[nm]], "user")) {
      next
    }
    value <- resolved[["values"]][[nm]]
    fields <- get_spec_fields(cls@properties[[nm]])
    if (
      !is.null(fields[["target_class"]]) &&
        !is.null(value) &&
        !S7_inherits(value) &&
        fields[["container"]] == "none"
    ) {
      value <- from_wire_object(value, fields[["target_class"]])
    }
    assign(nm, value, envir = envir)
  }
  invisible(NULL)
}


# %% coerce_setup_integers ----
#' Convert whole-number doubles to integer for integer-typed setup arguments
#'
#' R reads `20` as a double, and an integer-typed property admits only
#' integers. Each supplied argument whose declaration has type "integer" is
#' converted by `clean_int()`, which reaches inside a `tune_over()` domain and
#' a list, and aborts on a value that is not a whole number. Every other
#' argument is returned unchanged.
#'
#' @param cls S7 class: Class returned by the setup function.
#' @param values Named list: Supplied setup arguments.
#' @param envir Environment: Setup call frame, where converted values are
#'   assigned.
#'
#' @return `values`, converted.
#'
#' @author EDG
#' @keywords internal
#' @noRd
coerce_setup_integers <- function(cls, values, envir) {
  for (nm in names(values)) {
    value <- values[[nm]]
    if (is.null(value) || is.integer(value)) {
      next
    }
    fields <- get_spec_fields(cls@properties[[nm]])
    if (!identical(fields[["type"]], "integer")) {
      next
    }
    value <- clean_int(value, arg_name = nm)
    values[[nm]] <- value
    assign(nm, value, envir = envir)
  }
  values
} # /rtemis::coerce_setup_integers


# %% validate_default_policies ----
#' Check input policy dependencies and result types at declaration
#' @param cls S7 class: Owning class.
#' @return NULL, invisibly.
#' @keywords internal
#' @noRd
validate_default_policies <- function(cls) {
  policies <- class_default_policies(cls)
  types <- function(expr) {
    if (is.null(expr)) {
      return("null")
    }
    if (!is.list(expr)) {
      return(
        if (is.logical(expr)) {
          "boolean"
        } else if (is.character(expr)) {
          "string"
        } else if (is.integer(expr)) {
          "integer"
        } else {
          "number"
        }
      )
    }
    op <- names(expr)[[1L]]
    args <- expr[[1L]]
    if (op == "var") {
      spec <- get_spec(cls@properties[[args]])
      if (is.null(spec)) {
        rtemis.core::abort(
          "Default expressions require typed input: ",
          args,
          ".",
          class = "rtemis_schema_error"
        )
      }
      return(c(
        if (spec@container == "none") spec@type else "collection",
        if (spec@nullable) "null"
      ))
    }
    operands <- lapply(args, types)
    if (op == "if") {
      if (!identical(operands[[1L]], "boolean")) {
        rtemis.core::abort(
          "Default conditions must have Boolean type.",
          class = "rtemis_schema_error"
        )
      }
      return(unique(c(operands[[2L]], operands[[3L]])))
    }
    if (op %in% c("===", "!==")) {
      return("boolean")
    }
    if (any(!unlist(operands) %in% c("integer", "number"))) {
      rtemis.core::abort(
        "Default arithmetic requires numeric scalar types.",
        class = "rtemis_schema_error"
      )
    }
    if (op %in% c(">", "<", ">=", "<=")) {
      "boolean"
    } else if (op != "/" && all(unlist(operands) == "integer")) {
      "integer"
    } else {
      "number"
    }
  }
  visited <- active <- character()
  visit <- function(nm) {
    if (nm %in% active) {
      rtemis.core::abort(
        "Cyclic default dependency at ",
        cls@name,
        "@",
        nm,
        ".",
        class = "rtemis_schema_error"
      )
    }
    if (nm %in% visited) {
      return(invisible(NULL))
    }
    active <<- c(active, nm)
    policy <- policies[[nm]]
    if (!is.null(policy) && policy@kind == "expression") {
      for (dep in default_expression_dependencies(policy@expression)) {
        visit(dep)
      }
      spec <- get_spec(cls@properties[[nm]])
      allowed <- c(
        spec@type,
        if (spec@type == "number") "integer",
        if (spec@nullable) "null"
      )
      if (any(!types(policy@expression) %in% allowed)) {
        rtemis.core::abort(
          cls@name,
          "@",
          nm,
          " default expression has an incompatible result type.",
          class = "rtemis_schema_error"
        )
      }
    }
    active <<- setdiff(active, nm)
    visited <<- c(visited, nm)
    invisible(NULL)
  }
  for (nm in names(policies)) {
    visit(nm)
  }
  invisible(NULL)
}


# %% resolve_config_defaults ----
#' Resolve input defaults throughout typed configuration references
#' @param cls S7 class: Concrete configuration class.
#' @param values Named list: Authored R values, retaining explicit NULL keys.
#' @param context Optional List: Runtime values keyed by property or instance pointer.
#' @param path Character: Current instance pointer.
#' @return List containing JSON-ready values, applied origins and pending requirements.
#' @keywords internal
#' @noRd
resolve_config_defaults <- function(cls, values, context = NULL, path = "") {
  if (length(strsplit(path, "/", fixed = TRUE)[[1L]]) > 128L) {
    rtemis.core::abort(
      "Cyclic default expansion at ",
      path,
      ".",
      class = "rtemis_schema_error"
    )
  }
  local_context <- context
  for (nm in names(cls@properties)) {
    pointer <- paste0(path, "/", default_pointer(nm))
    if (pointer %in% names(context)) local_context[nm] <- context[pointer]
  }
  result <- resolve_class_defaults(cls, values, local_context)
  origins <- result[["origins"]]
  origins <- origins[!vapply(origins, identical, logical(1L), "user")]
  if (length(origins)) {
    names(origins) <- paste0(
      path,
      "/",
      vapply(names(origins), default_pointer, character(1L))
    )
  }
  pending <- result[["pending"]]
  if (length(pending)) {
    names(pending) <- paste0(
      path,
      "/",
      vapply(names(pending), default_pointer, character(1L))
    )
  }
  values <- result[["values"]]
  descend <- function(value, fields, pointer) {
    target <- fields[["target_class"]]
    if (S7_inherits(value)) {
      child <- S7_class(value)
      value <- default_wire_value(value)
    } else {
      if (
        !is.null(fields[["alternate_class"]]) &&
          fields[["presence_key"]] %in% names(value)
      ) {
        target <- fields[["alternate_class"]]
      }
      parts <- strsplit(target, "::", fixed = TRUE)[[1L]]
      child <- get(parts[[2L]], asNamespace(parts[[1L]]), inherits = FALSE)
      publication <- schema_publication(child)
      if (!is.null(publication) && publication@role == "family") {
        family <- reference_family(target)
        matches <- Filter(
          function(leaf) {
            identical(
              discriminator_value(leaf[["cls"]], family[["discriminator"]]),
              value[[family[["discriminator"]]]]
            )
          },
          family[["algorithms"]]
        )
        if (!length(matches)) {
          rtemis.core::abort(
            "A referenced family requires one discriminator at ",
            pointer,
            ".",
            class = "rtemis_schema_error"
          )
        }
        child <- matches[[1L]][["cls"]]
      }
    }
    for (nm in intersect(names(value), names(child@properties))) {
      item_fields <- get_spec_fields(child@properties[[nm]])
      if (is.null(item_fields) || !is.null(item_fields[["target_class"]])) {
        next
      }
      if (item_fields[["type"]] == "integer" && is.numeric(value[[nm]])) {
        value[[nm]] <- clean_int(value[[nm]])
      }
      if (
        item_fields[["container"]] == "array" &&
          is.list(value[[nm]]) &&
          is.null(item_fields[["items"]])
      ) {
        value[[nm]] <- unlist(value[[nm]], use.names = FALSE)
      }
    }
    resolved <- resolve_config_defaults(child, value, context, pointer)
    origins <<- c(origins, resolved[["origins"]])
    pending <<- c(pending, resolved[["pending"]])
    resolved[["values"]]
  }
  for (nm in names(values)) {
    fields <- get_spec_fields(cls@properties[[nm]])
    if (is.null(fields) || is.null(values[[nm]])) {
      next
    }
    if (is.null(fields[["target_class"]])) {
      values[nm] <- list(default_wire_value(values[[nm]], fields))
      next
    }
    pointer <- paste0(path, "/", default_pointer(nm))
    values[[nm]] <- if (fields[["container"]] == "none") {
      descend(values[[nm]], fields, pointer)
    } else {
      collection <- values[[nm]]
      result <- lapply(seq_along(collection), function(i) {
        key <- if (is.null(names(collection))) {
          as.character(i - 1L)
        } else {
          default_pointer(names(collection)[[i]])
        }
        descend(collection[[i]], fields, paste0(pointer, "/", key))
      })
      names(result) <- names(collection)
      result
    }
  }
  if (!length(values)) {
    names(values) <- character()
  }
  list(
    values = values,
    origins = origins,
    pending = pending,
    complete = !length(pending)
  )
}

# 025_SchemaCatalog.R
# ::rtemis::
# 2026- EDG rtemis.org

# The installed namespace is immutable. Development loads recreate this cache;
# explicit class inventories are always inspected independently.
.schema_catalog_cache <- new.env(parent = emptyenv())

# %% SchemaPublication ----
#' Publication metadata owned by one class
#'
#' @field role Character \{"family", "leaf", "document", "inline"\}: Publication role.
#' @field slug Optional Character: Explicit URL segment.
#' @field title Optional Character: Published title.
#' @field description Character: Published description.
#' @field discriminator Optional Character: Family dispatch property.
#' @field discriminator_description Optional Character: Dispatch property help.
#' @field order Integer [1, Inf): Presentation order within the publication role.
#' @field structural Optional Character vector: Properties an authored document must state, because without them it has no meaning and no default can supply them.
#' @field kind Character \{"config", "pipeline", "report", "component"\}: Document kind.
#' @field scope Character \{"shared", "implementation"\}: Contract portability.
#' @field domain Character: Registry subject area, independent of its producer.
#' @field record_provenance,record_session Optional Character: Qualified class identities for record supplements.
#' @field record_folds Optional Character vector: Config properties resolved for each fold.
#' @field record_metrics Optional Character vector: Qualified metric class identities.
#' @field record_metrics_shape Character \{"object", "samples"\}: Metric storage shape.
#' @author EDG
#' @keywords internal
#' @noRd
SchemaPublication <- new_class(
  name = "SchemaPublication",
  package = "rtemis",
  properties = list(
    scope = prop_string(
      "implementation",
      enum = c("shared", "implementation"),
      description = "Whether the contract is shared across implementations or owned by one implementation."
    ),
    domain = prop_string(
      "ml",
      description = "Registry subject area, independent of the generating package."
    ),
    role = prop_string(
      "document",
      enum = c("family", "leaf", "document", "inline"),
      description = "Publication role of this class."
    ),
    slug = prop_string(
      NULL,
      nullable = TRUE,
      description = "Explicit URL segment when the class name does not determine it."
    ),
    title = prop_string(
      NULL,
      nullable = TRUE,
      description = "Published title when a distinct title is needed."
    ),
    description = prop_string(
      "",
      description = "Description of this class for schema consumers."
    ),
    discriminator = prop_string(
      NULL,
      nullable = TRUE,
      description = "Property that selects a family member."
    ),
    discriminator_description = prop_string(
      NULL,
      nullable = TRUE,
      description = "Description of the family selection property."
    ),
    order = prop_integer(
      1L,
      min = 1L,
      description = "Presentation order within a publication role."
    ),
    record_provenance = prop_string(
      NULL,
      nullable = TRUE,
      description = "Qualified provenance class carried by this pipeline's record."
    ),
    record_session = prop_string(
      NULL,
      nullable = TRUE,
      description = "Qualified class identifying the execution session sidecar."
    ),
    record_folds = prop_string(
      NULL,
      nullable = TRUE,
      vector = TRUE,
      unique_items = TRUE,
      description = "Config properties resolved independently for each outer fold."
    ),
    record_metrics = prop_string(
      NULL,
      nullable = TRUE,
      vector = TRUE,
      unique_items = TRUE,
      description = "Qualified classes of metrics produced by this pipeline."
    ),
    record_metrics_shape = prop_string(
      "object",
      enum = c("object", "samples"),
      description = "Whether metrics form one object or a map of samples with resampling summaries."
    ),
    structural = prop_string(
      NULL,
      nullable = TRUE,
      vector = TRUE,
      unique_items = TRUE,
      description = "Properties an authored document must state, because no default can supply them."
    ),
    kind = prop_string(
      "config",
      enum = c("config", "pipeline", "report", "component"),
      description = "Document behavior for input, record, or report generation."
    )
  ),
  validator = function(self) {
    if (!grepl("^[a-z][a-z0-9_-]*$", self@domain)) {
      return("@domain must be a lowercase identifier starting with a letter.")
    }
    supplements <- c(
      self@record_provenance,
      self@record_session,
      self@record_metrics
    )
    if (
      length(supplements) &&
        any(
          !grepl("^[A-Za-z][A-Za-z0-9.]*::[A-Za-z][A-Za-z0-9._]*$", supplements)
        )
    ) {
      return("record supplement targets must be qualified class identities.")
    }
    if (
      (length(supplements) || !is.null(self@record_folds)) &&
        self@kind != "pipeline"
    ) {
      return("record supplements require kind 'pipeline'.")
    }
    if (
      self@record_metrics_shape == "object" && length(self@record_metrics) > 1L
    ) {
      return("object metrics require one target class.")
    }
    if (!nzchar(self@description)) {
      return("@description must be non-empty.")
    }
    if (!is.null(self@title) && !nzchar(self@title)) {
      return("@title must be non-empty.")
    }
    if (!is.null(self@slug) && !grepl("^[a-z][a-z0-9_-]*$", self@slug)) {
      return("@slug must be a lowercase URL segment starting with a letter.")
    }
    if (self@role %in% c("inline", "leaf") && !is.null(self@slug)) {
      return("inline and leaf classes do not declare independent URL slugs.")
    }
    if (self@role == "family") {
      if (is.null(self@discriminator) || !nzchar(self@discriminator)) {
        return("a family must declare @discriminator.")
      }
      if (
        is.null(self@discriminator_description) ||
          !nzchar(self@discriminator_description)
      ) {
        return("a family must describe its discriminator.")
      }
    } else if (
      !is.null(self@discriminator) || !is.null(self@discriminator_description)
    ) {
      return("only a family may declare a discriminator.")
    }
    if (
      !is.null(self@structural) &&
        !(self@role == "document" && self@kind == "config")
    ) {
      return("@structural is declared by a document of kind 'config'.")
    }
    if (self@role != "document" && self@kind != "config") {
      return("family roots and leaves have kind 'config'.")
    }
    NULL
  }
)


# %% repr.SchemaPublication ----
#' @keywords internal
#' @noRd
method(repr, SchemaPublication) <- function(x, output_type = NULL, ...) {
  fmt(
    paste0("SchemaPublication: ", x@role, " (", x@kind, ")"),
    output_type = output_type
  )
}


# %% class_validator ----
#' Build the validator a schema class passes to `S7::new_class()`
#'
#' The validator runs the class's native validator and its declared rules, and
#' carries the class's metadata environment as its `rtemis_class_metadata`
#' attribute (`class_metadata()`).
#'
#' @param original_validator Optional Function: The validator passed to
#'   `schema_class()`.
#' @param declared_rules List: Rule fields from `schema_rule_fields()`.
#' @param metadata Environment: The class's metadata environment.
#' @return Function of `self` returning a character vector of problems, or
#'   `NULL`. Its environment holds only the three arguments.
#' @keywords internal
#' @noRd
class_validator <- function(original_validator, declared_rules, metadata) {
  # Forcing the arguments drops the promises that refer to the caller's frame.
  force(original_validator)
  force(declared_rules)
  force(metadata)
  validator <- if (length(declared_rules)) {
    function(self) {
      c(
        if (!is.null(original_validator)) original_validator(self),
        validate_class_rules(self, declared_rules)
      )
    }
  } else if (!is.null(original_validator)) {
    original_validator
  } else {
    function(self) NULL
  }
  attr(validator, "rtemis_class_metadata") <- metadata
  validator
}


# %% class_metadata ----
#' Read metadata declared on a schema class
#'
#' `schema_class()` stores a class's metadata in one environment attached to
#' the validator it passes to `S7::new_class()`. An instance of an S7 release
#' after 0.2.2 refers to the class object `new_class()` returned, without
#' attributes set on the class later; the validator is part of that object.
#' The environment is shared by every copy of the class, so the namespace
#' binding and `S7::S7_class()` of an instance read the same metadata. A
#' subclass declared with `S7::new_class()` has its own validator and no
#' metadata, so metadata does not inherit.
#'
#' @param cls S7 class.
#' @param name Character \{"publication", "rules", "native_validator",
#'   "defaults", "reporting", "artifact_schema", "artifact_policies"\}: Field.
#' @return The field's value, or NULL when the class declares none.
#' @keywords internal
#' @noRd
class_metadata <- function(cls, name) {
  store <- class_metadata_store(cls)
  if (is.null(store)) NULL else get0(name, envir = store, inherits = FALSE)
}


# %% class_metadata_store ----
#' The metadata environment of a schema class
#' @param cls S7 class.
#' @return Environment, or NULL for a class not declared by `schema_class()`.
#' @keywords internal
#' @noRd
class_metadata_store <- function(cls) {
  if (!inherits(cls, "S7_class") || !is.function(cls@validator)) {
    return(NULL)
  }
  attr(cls@validator, "rtemis_class_metadata", exact = TRUE)
}


# %% schema_class ----
#' Define an S7 class with its own publication contract
#'
#' @param ... Arguments: Passed to `S7::new_class()`.
#' @param publication Optional `SchemaPublication`: This class's publication metadata.
#' @param rules List of `SchemaRule` objects: Invariants declared by this class.
#' @param defaults Optional List: Named DefaultPolicy overrides for this class.
#' @param reporting Optional List: Reporting metadata for this class, published
#'   in the `reporting/v1` artifact. `primary` is a character vector of the
#'   class's settings a writeup's main hyperparameter table lists for every
#'   fit (`schema_reporting()`).
#' @param artifact_schema Optional List: The JSON Schema a class reconstructed
#'   by `JSONSchema_to_S7()` was read from.
#' @param artifact_policies Optional List: The DefaultPolicy objects read with
#'   `artifact_schema`.
#' @return S7 class with validated, non-inheriting metadata in
#'   `class_metadata()`.
#' @keywords internal
#' @noRd
schema_class <- function(
  ...,
  publication = NULL,
  rules = list(),
  defaults = NULL,
  reporting = NULL,
  artifact_schema = NULL,
  artifact_policies = NULL
) {
  if (!is.null(publication)) {
    check_is_S7(publication, SchemaPublication)
  }
  if (!is.list(rules)) {
    rtemis.core::abort(
      "`rules` must be a list of SchemaRule objects.",
      class = "rtemis_type_error"
    )
  }
  declared_rules <- lapply(rules, schema_rule_fields)
  args <- list(...)
  original_validator <- args[["validator"]]
  # S7 rejects an override that widens an inherited property's type inside
  # `new_class()`; the inherited contract is checked first so the error names
  # the rtemis rule.
  declared <- as.list(
    match.call(S7::new_class, as.call(c(list(quote(new_class)), args)))
  )[-1L]
  validate_inherited_property_contracts(
    declared[["properties"]],
    declared[["parent"]],
    declared[["name"]]
  )
  metadata <- new.env(parent = emptyenv())
  metadata[["native_validator"]] <- original_validator
  metadata[["artifact_schema"]] <- artifact_schema
  metadata[["artifact_policies"]] <- artifact_policies
  args[["validator"]] <- class_validator(
    original_validator,
    declared_rules,
    metadata
  )
  # The caller's frame becomes the environment of the S7 constructor. Called
  # from this frame, the constructor would enclose `args` and `cls`, and the
  # lazy-load database would store a copy of both with every class.
  cls <- do.call(new_class, args, envir = parent.frame())
  if (!is.null(defaults)) {
    if (
      !is.list(defaults) ||
        is.null(names(defaults)) ||
        anyDuplicated(names(defaults)) ||
        any(!names(defaults) %in% names(cls@properties))
    ) {
      rtemis.core::abort(
        "Class defaults must name distinct declared properties.",
        class = "rtemis_schema_error"
      )
    }
    for (policy in defaults) {
      check_is_S7(policy, DefaultPolicy)
    }
    metadata[["defaults"]] <- lapply(defaults, props)
  }
  validate_default_policies(cls)
  if (!is.null(reporting)) {
    metadata[["reporting"]] <- validate_reporting(reporting, cls)
  }
  if (length(declared_rules)) {
    metadata[["rules"]] <- declared_rules
  }
  inherited_rules <- schema_rules(cls)
  if (length(inherited_rules)) {
    ids <- vapply(inherited_rules, `[[`, character(1L), "id")
    if (anyDuplicated(ids)) {
      rtemis.core::abort(
        "Duplicate class rule identity in ",
        cls@name,
        ".",
        class = "rtemis_schema_error"
      )
    }
    for (rule in inherited_rules) {
      validate_rule_declaration(rule, cls)
    }
  }
  if (is.null(publication)) {
    lockEnvironment(metadata, bindings = TRUE)
    return(cls)
  }
  for (nm in publication@record_folds) {
    if (is.null(get_spec_fields(cls@properties[[nm]])[["target_class"]])) {
      rtemis.core::abort(
        "Fold property ",
        nm,
        " must declare a class reference.",
        class = "rtemis_schema_error"
      )
    }
  }
  undeclared <- setdiff(publication@structural, names(cls@properties))
  if (length(undeclared) > 0L) {
    rtemis.core::abort(
      "Structural properties must be declared by ",
      cls@name,
      "; undeclared: ",
      paste(undeclared, collapse = ", "),
      ".",
      class = "rtemis_schema_error"
    )
  }
  if (publication@role == "leaf" && isTRUE(cls@abstract)) {
    rtemis.core::abort(
      "A published leaf must be concrete: ",
      cls@name,
      ".",
      class = "rtemis_schema_error"
    )
  }
  if (
    publication@role == "family" &&
      !publication@discriminator %in% names(cls@properties)
  ) {
    rtemis.core::abort(
      "Family ",
      cls@name,
      " does not declare its discriminator.",
      class = "rtemis_schema_error"
    )
  }
  rtemis.core::assert_description_language(
    list(description = publication@description),
    cls@name
  )
  if (
    publication@role == "document" &&
      publication@kind %in% c("config", "pipeline")
  ) {
    validate_reference_discriminators(cls)
  }
  metadata[["publication"]] <- S7::props(publication)
  # Lazy loading restores the environment lock of a namespace class but not
  # its binding locks: an installed class refuses new fields, and no code
  # writes its fields after this function returns.
  lockEnvironment(metadata, bindings = TRUE)
  cls
}


# %% validate_reference_discriminators ----
#' Refuse a document property that shadows a referenced family's discriminator
#'
#' An authored document (a config or a pipeline) has no discriminator of its
#' own, so a property named like the discriminator of a family one of its
#' properties references can only be a second copy of that fact -- and a reader
#' with nothing but the schema has no rule for which copy wins. A family leaf
#' legitimately carries its own discriminator beside a reference to the same
#' family (a meta-learner's `algorithm` beside its base learners'), which is why
#' the check is scoped to documents.
#'
#' Only families already declared when the document is declared can be
#' checked, which is the case for a same-package reference in collation order;
#' an unresolved target is skipped.
#'
#' @param cls S7 class: The document class, with its inherited properties.
#' @return NULL, invisibly; aborts with class `rtemis_schema_error`.
#' @keywords internal
#' @noRd
validate_reference_discriminators <- function(cls) {
  own <- names(cls@properties)
  for (nm in own) {
    fields <- get_spec_fields(cls@properties[[nm]])
    targets <- unique(c(
      fields[["target_class"]],
      fields[["alternate_class"]],
      fields[["items"]][["target_class"]]
    ))
    for (target in targets) {
      family <- declared_class(target)
      if (is.null(family)) {
        next
      }
      publication <- class_metadata(family, "publication")
      if (is.null(publication) || !identical(publication[["role"]], "family")) {
        next
      }
      discriminator <- publication[["discriminator"]]
      if (discriminator %in% setdiff(own, nm)) {
        rtemis.core::abort(
          cls@name,
          " declares `",
          discriminator,
          "` beside `",
          nm,
          "`, which references the ",
          family@name,
          " family whose discriminator is `",
          discriminator,
          "`; name the variant once, inside `",
          nm,
          "`.",
          class = "rtemis_schema_error"
        )
      }
    }
  }
  invisible(NULL)
}


# %% declared_class ----
#' Resolve a qualified class identity to a class already declared
#' @param target Character: `package::Class`.
#' @return S7 class, or NULL when the package is not loaded or the class is not
#' yet declared.
#' @keywords internal
#' @noRd
declared_class <- function(target) {
  parts <- strsplit(target, "::", fixed = TRUE)[[1L]]
  if (length(parts) != 2L || !isNamespaceLoaded(parts[[1L]])) {
    return(NULL)
  }
  cls <- get0(parts[[2L]], envir = asNamespace(parts[[1L]]), inherits = FALSE)
  if (!inherits(cls, "S7_class")) {
    return(NULL)
  }
  cls
}


# %% property_validation_contract ----
#' Extract the inherited validation contract from property metadata
#' @param fields Optional named list: Property specification fields.
#' @return Named list excluding defaults and presentation metadata, or NULL.
#' @keywords internal
#' @noRd
property_validation_contract <- function(fields) {
  if (is.null(fields)) {
    return(NULL)
  }
  fields[c(
    "default",
    "default_present",
    "default_policy",
    "description",
    "group"
  )] <- NULL
  if (!is.null(fields[["alternatives"]])) {
    fields[["alternatives"]] <- lapply(
      fields[["alternatives"]],
      property_validation_contract
    )
  }
  if (!is.null(fields[["items"]])) {
    fields[["items"]] <- property_validation_contract(fields[["items"]])
  }
  if (!is.null(fields[["members"]])) {
    fields[["members"]] <- lapply(
      fields[["members"]],
      property_validation_contract
    )
  }
  fields
}


# %% validate_inherited_property_contracts ----
#' Check property declarations against retained ancestor validators
#' @param properties Optional List: Properties a class declares, as passed to
#'   `S7::new_class()`.
#' @param parent Optional S7 class: The parent the class declares.
#' @param name Character: Name of the class being declared, for messages.
#' @return NULL, invisibly. Invalid overrides raise a schema error.
#' @keywords internal
#' @noRd
validate_inherited_property_contracts <- function(properties, parent, name) {
  if (!inherits(parent, "S7_class") || !length(properties)) {
    return(invisible(NULL))
  }
  # S7 runs ancestor property validators on descendant instances as well.
  for (ancestor in c(list(parent), schema_class_ancestors(parent))) {
    for (nm in intersect(names(ancestor@properties), names(properties))) {
      inherited <- get_spec_fields(ancestor@properties[[nm]])
      if (is.null(inherited)) {
        next
      }
      declared <- get_spec_fields(properties[[nm]])
      if (
        !identical(
          property_validation_contract(inherited),
          property_validation_contract(declared)
        )
      ) {
        rtemis.core::abort(
          name,
          " has an unsupported type, value shape, or constraint override for inherited @",
          nm,
          "; keep its validation contract unchanged.",
          class = "rtemis_schema_error"
        )
      }
      # S7's generated constructor keeps the ancestor's formal default.
      if (
        !identical(
          inherited[c("default", "default_present")],
          declared[c("default", "default_present")]
        )
      ) {
        rtemis.core::abort(
          name,
          " changes the declaration default for inherited @",
          nm,
          "; keep its declaration default unchanged and declare input resolution with class defaults.",
          class = "rtemis_schema_error"
        )
      }
    }
  }
  invisible(NULL)
}


# %% schema_publication ----
#' Read publication metadata declared on exactly one class
#' @param cls S7 class: Class to inspect.
#' @return `SchemaPublication` or NULL when the class is unpublished.
#' @keywords internal
#' @noRd
schema_publication <- function(cls) {
  fields <- class_metadata(cls, "publication")
  if (is.null(fields)) NULL else do.call(SchemaPublication, fields)
}


# %% validate_reporting ----
#' Validate a class's reporting metadata
#'
#' @param reporting List: As passed to `schema_class(reporting = )`.
#' @param cls S7 class: Declaring class.
#' @return `reporting`, with `primary` as a character vector.
#' @keywords internal
#' @noRd
validate_reporting <- function(reporting, cls) {
  if (
    !is.list(reporting) ||
      !identical(names(reporting), "primary") ||
      !is.character(reporting[["primary"]]) ||
      !is.null(dim(reporting[["primary"]])) ||
      anyNA(reporting[["primary"]]) ||
      anyDuplicated(reporting[["primary"]])
  ) {
    rtemis.core::abort(
      "Class reporting of ",
      cls@name,
      " must be list(primary = <distinct property names>).",
      class = "rtemis_schema_error"
    )
  }
  primary <- reporting[["primary"]]
  settings <- names(cls@properties)[vapply(
    cls@properties,
    function(p) {
      !is.null(get_spec_fields(p)) && !identical(prop_role(p), "state")
    },
    logical(1L)
  )]
  unknown <- setdiff(primary, settings)
  if (length(unknown)) {
    rtemis.core::abort(
      "Primary hyperparameters of ",
      cls@name,
      " must be declared settings of the class: ",
      paste(unknown, collapse = ", "),
      ".",
      class = "rtemis_schema_error"
    )
  }
  list(primary = primary)
} # /rtemis::validate_reporting


# %% schema_reporting ----
#' Read a class's reporting metadata
#'
#' Reporting does not inherit: each published class declares its own.
#'
#' @param cls S7 class.
#' @return List with `primary`, or NULL when the class declares none.
#' @keywords internal
#' @noRd
schema_reporting <- function(cls) {
  class_metadata(cls, "reporting")
} # /rtemis::schema_reporting


# %% schema_native_validator ----
#' Read validation authored outside the portable rule declarations
#' @param cls S7 class: Declaring class, without inherited validators.
#' @return Function or NULL.
#' @keywords internal
#' @noRd
schema_native_validator <- function(cls) {
  if (is.null(class_metadata_store(cls))) {
    cls@validator
  } else {
    class_metadata(cls, "native_validator")
  }
}


# %% schema_class_ancestors ----
#' Read a class's S7 ancestors without constructing an instance
#' @param cls S7 class: Class to inspect.
#' @return List of ancestor class objects, nearest first.
#' @keywords internal
#' @noRd
schema_class_ancestors <- function(cls) {
  out <- list()
  cls <- cls@parent
  # Compared by name: the `S7_object` held by a class is a separate copy of
  # `S7::S7_object` under S7 releases after 0.2.2.
  while (inherits(cls, "S7_class") && !identical(cls@name, "S7_object")) {
    out[[length(out) + 1L]] <- cls
    cls <- cls@parent
  }
  out
}


# %% schema_publication_annotation ----
#' Publish class identity and intent for catalog consumers
#' @param cls S7 class: Class to inspect.
#' @return Named list or NULL for an unpublished class.
#' @keywords internal
#' @noRd
schema_publication_annotation <- function(cls) {
  if (is.null(cls)) {
    return(NULL)
  }
  publication <- schema_publication(cls)
  if (is.null(publication)) {
    return(NULL)
  }
  annotation <- list(
    producer = cls@package,
    language = "r",
    scope = publication@scope,
    domain = publication@domain,
    class = paste0(cls@package, "::", cls@name),
    role = publication@role,
    kind = publication@kind,
    order = publication@order
  )
  parent <- cls@parent
  parent_publication <- if (inherits(parent, "S7_class")) {
    schema_publication(parent)
  }
  if (
    publication@role == "document" &&
      !is.null(parent_publication) &&
      parent_publication@role == "document"
  ) {
    annotation[["parent"]] <- paste0(parent@package, "::", parent@name)
  }
  annotation
}


# %% schema_algorithm_descriptions ----
#' Read algorithm prose from the classes that publish it
#'
#' A schema description is a sentence, but every caller uses it as a name
#' inside its own sentence ("Ranger random forest was used for ..."), so the
#' closing period is dropped here, once for every caller.
#'
#' @param base S7 class: Published family root.
#' @return Named character vector keyed by discriminator value.
#' @keywords internal
#' @noRd
schema_algorithm_descriptions <- function(base) {
  families <- Filter(
    function(f) identical(f[["base_class"]], base),
    schema_catalog()[["families"]]
  )
  if (length(families) != 1L) {
    rtemis.core::abort(
      "Algorithm descriptions require a published family.",
      class = "rtemis_schema_error"
    )
  }
  family <- families[[1L]]
  stats::setNames(
    sub(
      "\\.$",
      "",
      vapply(family[["algorithms"]], `[[`, character(1L), "desc")
    ),
    vapply(
      family[["algorithms"]],
      function(a) discriminator_value(a[["cls"]], family[["discriminator"]]),
      character(1L)
    )
  )
}


# %% schema_algorithm_class ----
#' The published leaf class behind one algorithm name of a family
#' @param base S7 class: The family's abstract base.
#' @param name Character: The discriminator value, in the registry's spelling.
#' @return S7 class.
#' @keywords internal
#' @noRd
schema_algorithm_class <- function(base, name) {
  families <- Filter(
    function(f) identical(f[["base_class"]], base),
    schema_catalog()[["families"]]
  )
  if (length(families) != 1L) {
    rtemis.core::abort(
      "Algorithm classes require a published family.",
      class = "rtemis_schema_error"
    )
  }
  family <- families[[1L]]
  for (a in family[["algorithms"]]) {
    if (
      identical(
        discriminator_value(a[["cls"]], family[["discriminator"]]),
        name
      )
    ) {
      return(a[["cls"]])
    }
  }
  rtemis.core::abort(
    "No published ",
    base@name,
    " variant named `",
    name,
    "`.",
    class = c("rtemis_value_error", "rtemis_input_error")
  )
} # /rtemis::schema_algorithm_class


# %% schema_record_arguments ----
#' Resolve the record supplements declared on one pipeline class
#' @param cls S7 class: Pipeline class.
#' @param catalog Named list: Discovered publication catalog.
#' @param base_url Character: Schema publication base URL.
#' @return Named list of arguments for `S7_to_JSONSchema()`.
#' @keywords internal
#' @noRd
schema_record_arguments <- function(cls, catalog, base_url) {
  publication <- schema_publication(cls)
  urls <- schema_reference_urls(catalog, base_url, record = TRUE)
  resolve <- function(target) {
    if (is.null(target)) {
      return(NULL)
    }
    result <- unname(urls[target])
    if (anyNA(result)) {
      rtemis.core::abort(
        "Unpublished record supplement: ",
        paste(target[is.na(result)], collapse = ", "),
        ".",
        class = "rtemis_schema_error"
      )
    }
    result
  }
  folds <- publication@record_folds
  fold_refs <- if (!is.null(folds)) {
    stats::setNames(
      vapply(
        folds,
        function(nm) {
          resolve(get_spec_fields(cls@properties[[nm]])[["target_class"]])
        },
        character(1L)
      ),
      folds
    )
  }
  metrics <- resolve(publication@record_metrics)
  list(
    provenance_url = resolve(publication@record_provenance),
    session_url = resolve(publication@record_session),
    fold_refs = fold_refs,
    metrics_refs = if (publication@record_metrics_shape == "samples") metrics,
    metrics_ref = if (publication@record_metrics_shape == "object") metrics
  )
}


# %% schema_catalog ----
#' Discover the package's own explicitly published class declarations
#'
#' Discovery never constructs a class instance. Aliases are deduplicated by
#' class identity, and a family root does not opt descendants into publication.
#'
#' @param classes Optional named list: S7 classes to inspect; otherwise the
#' namespace bindings named in `.published_class_names`, or, while the
#' namespace is being built, every namespace binding.
#' @return Named list with derived family and standalone publication entries.
#' @keywords internal
#' @noRd
schema_catalog <- function(classes = NULL) {
  cacheable <- is.null(classes) &&
    (isTRUE(.schema_catalog_cache[["ready"]]) ||
      environmentIsLocked(asNamespace("rtemis")))
  if (cacheable && !is.null(.schema_catalog_cache[["value"]])) {
    return(.schema_catalog_cache[["value"]])
  }
  if (is.null(classes)) {
    ns <- asNamespace("rtemis")
    names <- if (exists(".published_class_names", ns, inherits = FALSE)) {
      ns[[".published_class_names"]]
    } else {
      ls(ns, all.names = TRUE)
    }
    classes <- mget(names, ns, inherits = FALSE)
  }
  classes <- Filter(
    function(cls) {
      inherits(cls, "S7_class") &&
        identical(cls@package, "rtemis") &&
        !is.null(class_metadata(cls, "publication"))
    },
    classes
  )
  unique_classes <- list()
  for (cls in classes) {
    previous <- unique_classes[[cls@name]]
    if (!is.null(previous) && !identical(previous, cls)) {
      rtemis.core::abort(
        "Ambiguous published class identity: ",
        cls@name,
        ".",
        class = "rtemis_schema_error"
      )
    }
    unique_classes[[cls@name]] <- cls
  }
  metadata <- lapply(unique_classes, schema_publication)
  ordered <- order(
    vapply(metadata, function(m) m@order, integer(1L)),
    names(metadata)
  )
  unique_classes <- unique_classes[ordered]
  metadata <- metadata[ordered]
  families <- list()
  documents <- list()
  inline <- list()
  root_names <- names(Filter(function(m) m@role == "family", metadata))
  slugs <- vapply(metadata, function(m) m@slug %||% "", character(1L))
  for (nm in names(unique_classes)) {
    cls <- unique_classes[[nm]]
    m <- metadata[[nm]]
    if (m@role == "inline") {
      inline[[paste0(cls@package, "::", cls@name)]] <- list(
        cls = cls,
        title = m@title %||% cls@name,
        description = m@description
      )
      next
    }
    if (m@role == "leaf") {
      next
    }
    slug <- m@slug %||% tolower(sub("Config$", "", cls@name))
    if (slug %in% c(names(families), names(documents))) {
      rtemis.core::abort(
        "Duplicate schema slug: ",
        slug,
        ".",
        class = "rtemis_schema_error"
      )
    }
    slugs[[nm]] <- slug
    if (m@role == "family") {
      families[[slug]] <- list(
        base_class = cls,
        title = m@title %||% paste0("rtemis ", cls@name),
        description = m@description,
        discriminator = m@discriminator,
        discriminator_description = m@discriminator_description,
        algorithms = list()
      )
    } else {
      documents[[slug]] <- list(
        cls = cls,
        title = m@title %||% paste0("rtemis ", cls@name),
        description = m@description,
        kind = m@kind
      )
    }
  }
  for (nm in names(unique_classes)) {
    if (metadata[[nm]]@role != "leaf") {
      next
    }
    cls <- unique_classes[[nm]]
    roots <- intersect(
      vapply(schema_class_ancestors(cls), function(a) a@name, character(1L)),
      root_names
    )
    if (length(roots) != 1L) {
      rtemis.core::abort(
        "Published leaf ",
        nm,
        " must belong to exactly one published family; found ",
        length(roots),
        ".",
        class = "rtemis_schema_error"
      )
    }
    slug <- slugs[[roots[[1L]]]]
    family <- families[[slug]]
    value <- discriminator_value(cls, family[["discriminator"]])
    existing <- vapply(
      family[["algorithms"]],
      function(a) {
        discriminator_value(a[["cls"]], family[["discriminator"]])
      },
      character(1L)
    )
    if (tolower(value) %in% tolower(existing)) {
      rtemis.core::abort(
        "Duplicate discriminator value or leaf URL in ",
        slug,
        ": ",
        value,
        ".",
        class = "rtemis_schema_error"
      )
    }
    family[["algorithms"]][[length(existing) + 1L]] <- list(
      cls = cls,
      title = metadata[[nm]]@title %||% paste0("rtemis ", cls@name),
      desc = metadata[[nm]]@description
    )
    families[[slug]] <- family
  }
  empty <- names(Filter(function(f) length(f[["algorithms"]]) == 0L, families))
  if (length(empty)) {
    rtemis.core::abort(
      "Published families without leaves: ",
      paste(empty, collapse = ", "),
      ".",
      class = "rtemis_schema_error"
    )
  }
  out <- list(families = families, flat_configs = documents, inline = inline)
  if (cacheable) {
    .schema_catalog_cache[["value"]] <- out
  }
  out
}

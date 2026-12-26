# test_SemanticRules.R
# ::rtemis::
# 2026- EDG rtemis.org

test_that("typed rules preserve native validation across boundary and candidate cases", {
  # Depends only on the package source; CI runs it.
  skip_on_cran()
  oracle <- new.env(parent = asNamespace("rtemis"))
  sys.source(test_path("fixtures", "schema-native-validators.R"), oracle)
  sys.source(test_path("fixtures", "schema-rule-cases.R"), oracle)
  classes <- unique(vapply(
    oracle[["schema_rule_cases"]](),
    `[[`,
    character(1L),
    "class"
  ))
  originals <- lapply(classes, function(nm) get(nm, asNamespace("rtemis")))
  names(originals) <- classes
  legacy <- lapply(classes, function(nm) {
    S7::new_class(
      paste0("Oracle", nm),
      properties = originals[[nm]]@properties,
      validator = oracle[[".legacy_validators"]][[nm]]
    )
  })
  names(legacy) <- classes
  rebuilt <- lapply(originals, function(cls) {
    schema <- S7_to_JSONSchema(
      cls,
      id = "https://example.org/contract/schema.json",
      base = family_base(cls)
    )
    # A property without a declared default is absent, not NULL.
    declared <- Filter(
      function(p) isTRUE(get_spec_fields(p)[["default_present"]]),
      Filter(prop_published, cls@properties)
    )
    defaults <- lapply(declared, function(p) get_spec_fields(p)[["default"]])
    # These classes contain primitive declarations and one nullable reference.
    defaults <- defaults[intersect(
      names(schema[["properties"]]),
      names(defaults)
    )]
    defaults <- defaults[!vapply(defaults, is.language, logical(1L))]
    JSONSchema_to_S7(
      jsonlite::fromJSON(
        jsonlite::toJSON(schema, auto_unbox = TRUE, null = "null"),
        simplifyVector = FALSE
      ),
      defaults = defaults
    )
  })
  for (case in oracle[["schema_rule_cases"]]()) {
    call <- function(cls) {
      tryCatch(
        {
          do.call(cls, case[["arguments"]])
          TRUE
        },
        error = function(e) FALSE
      )
    }
    expected <- case[["expected"]] %||% call(legacy[[case[["class"]]]])
    label <- paste(
      case[["class"]],
      paste(names(case[["arguments"]]), collapse = ",")
    )
    expect_identical(call(originals[[case[["class"]]]]), expected, info = label)
    expect_identical(call(rebuilt[[case[["class"]]]]), expected, info = label)
  }
})


test_that("rule declarations reject incompatible shapes before construction", {
  rule <- CompareFields(
    id = "test.comparison",
    left = "x",
    right = "y",
    message = "Choose valid counts."
  )
  expect_error(
    schema_class(
      "BadComparison",
      properties = list(
        x = prop_integer(1L, tunable = TRUE),
        y = prop_integer(2L)
      ),
      rules = list(rule)
    ),
    "unsupported type"
  )
  rule <- LengthMatches(
    id = "test.length",
    values = "x",
    count = "missing",
    message = "Match the length."
  )
  expect_error(
    schema_class(
      "BadLength",
      properties = list(x = prop_integer(1L, vector = TRUE)),
      rules = list(rule)
    ),
    "unsupported type"
  )
})


test_that("relational declarations reject ambiguous names and nested value shapes", {
  compare <- CompareFields(
    id = "test.comparison",
    left = "a.b",
    right = "z",
    message = "Reduce a.b."
  )
  expect_error(
    schema_class(
      "DottedRule",
      properties = list(a.b = prop_float(1), z = prop_float(2)),
      rules = list(compare)
    ),
    "contain no periods"
  )
  expect_error(
    schema_class(
      "NullableStringRule",
      properties = list(x = prop_string(NULL, nullable = TRUE)),
      rules = list(NonEmptyStrings(
        id = "test.empty",
        properties = "x",
        message = "Set x."
      ))
    ),
    "nonnullable"
  )
  expect_error(
    schema_class(
      "NestedArrayRule",
      properties = list(
        x = prop_array(prop_float(1, vector = TRUE), nullable = TRUE)
      ),
      rules = list(NonIncreasing(
        id = "test.order",
        property = "x",
        message = "Order x."
      ))
    ),
    "unsupported type"
  )
})


test_that("serialized rule discriminators and literals have unambiguous JSON types", {
  expect_error(
    schema_rule_from_fields(list(kind = 1L)),
    "kind must be one string"
  )
  for (value in list(I(TRUE), factor("yes"), c(named = 1))) {
    expect_error(
      SchemaPredicate(property = "x", equals = value),
      "without attributes"
    )
  }
})


test_that("inherited rules validate every concrete property override", {
  Parent <- schema_class(
    "ComparisonParent",
    properties = list(x = prop_float(1), y = prop_float(2)),
    rules = list(CompareFields(
      id = "test.parent",
      left = "x",
      right = "y",
      message = "Reduce x."
    ))
  )
  for (replacement in list(
    prop_float(1, vector = TRUE),
    prop_float(1, tunable = TRUE)
  )) {
    expect_error(
      schema_class(
        "ComparisonChild",
        parent = Parent,
        properties = list(x = replacement)
      ),
      "unsupported type"
    )
  }
})


test_that("inherited property contracts match retained S7 validation", {
  Parent <- schema_class(
    "ScalarConflictParent",
    properties = list(x = prop_integer(1L, max = 4L), y = prop_integer(1L)),
    rules = list(ForbidTogether(
      id = "test.inherited-conflict",
      message = "Reduce one value.",
      conditions = list(
        SchemaPredicate(property = "x", minimum = 2),
        SchemaPredicate(property = "y", minimum = 2)
      )
    ))
  )
  for (replacement in list(
    prop_integer(1L, max = 4L, tunable = TRUE),
    prop_integer(1L, max = 5L),
    S7::new_property(S7::class_integer)
  )) {
    expect_error(
      schema_class(
        "InvalidConflictChild",
        parent = Parent,
        properties = list(x = replacement)
      ),
      "validation contract unchanged"
    )
  }
  Child <- schema_class(
    "ScalarConflictChild",
    parent = Parent,
    properties = list(
      x = prop_integer(1L, max = 4L, description = "An amount.")
    )
  )
  expect_identical(get_spec_fields(Child@properties[["x"]])[["default"]], 1L)
  expect_identical(Child(x = 2L)@x, 2L)
  expect_error(Child(x = 2L, y = 2L), "test.inherited-conflict")
  validate <- jsonvalidate::json_validator(
    jsonlite::toJSON(
      S7_to_JSONSchema(Child, id = "https://example.org/child/schema.json"),
      auto_unbox = TRUE,
      null = "null"
    ),
    engine = "ajv"
  )
  expect_true(validate('{"x":2,"y":1}'))
  expect_false(validate('{"x":2,"y":2}'))
  expect_false(validate('{"x":{"candidates":[1,3]},"y":1}'))
})


# %% .evaluate_logic ----
# The operators `DisjointStrings` compiles to, read from the published
# condition without the package's compiler. A union alternative is judged by the
# JSON type of its value.
.evaluate_logic <- function(node, document) {
  if (!is.list(node)) {
    return(node)
  }
  op <- names(node)
  args <- node[[1L]]
  if (op == "var") {
    value <- document
    for (part in strsplit(args[[1L]], ".", fixed = TRUE)[[1L]]) {
      value <- if (is.list(value)) value[[part]]
    }
    return(value)
  }
  values <- lapply(args, .evaluate_logic, document = document)
  switch(
    op,
    and = all(vapply(values, isTRUE, logical(1L))),
    or = any(vapply(values, isTRUE, logical(1L))),
    `===` = identical(values[[1L]], values[[2L]]),
    `!==` = !identical(values[[1L]], values[[2L]]),
    `in` = is.character(values[[1L]]) && values[[1L]] %in% values[[2L]],
    stop("Operator without an evaluation: ", op)
  )
}


test_that("a config gives each column of its data one role", {
  schema <- S7_to_JSONSchema(
    SuperConfigPaths,
    base = family_base(SuperConfigPaths),
    id = "https://example.org/supervised/schema.json"
  )
  published <- schema[["x-rtemis"]][["validation"]][["rules"]]
  names(published) <- vapply(published, `[[`, character(1L), "id")
  expect_setequal(
    names(published),
    paste0(
      "superconfig.",
      c("outcome.weights", "survival.weights", "survival.features")
    )
  )
  corpus <- new.env(parent = asNamespace("rtemis"))
  sys.source(test_path("fixtures", "schema-rule-cases.R"), corpus)
  cases <- corpus[["config_role_cases"]]()
  expect_length(cases, 150L)
  for (i in seq_along(cases)) {
    document <- cases[[i]][["document"]]
    violated <- cases[[i]][["violated"]]
    outcome <- document[["outcome"]]
    message <- tryCatch(
      {
        setup_SuperConfig(
          outcome = if (is.list(outcome)) {
            do.call(setup_SurvivalOutcome, outcome)
          } else {
            outcome
          },
          features = document[["features"]],
          weights = document[["weights"]],
          positive_class = document[["positive_class"]]
        )
        ""
      },
      error = conditionMessage
    )
    reported <- vapply(
      names(violated),
      function(id) grepl(paste0("[", id, "]"), message, fixed = TRUE),
      logical(1L)
    )
    expect_identical(reported, violated, info = paste("case", i))
    expect_identical(
      vapply(
        published,
        function(rule) .evaluate_logic(rule[["condition"]], document),
        logical(1L)
      ),
      violated[names(published)],
      info = paste("case", i)
    )
  }
})


test_that("a survival outcome in the schema excludes a positive class", {
  schema <- S7_to_JSONSchema(
    SuperConfigPaths,
    base = family_base(SuperConfigPaths),
    id = "https://example.org/supervised/schema.json"
  )
  corpus <- new.env(parent = asNamespace("rtemis"))
  sys.source(test_path("fixtures", "schema-rule-cases.R"), corpus)
  roles <- corpus[["config_role_schema"]](schema)
  expect_identical(
    vapply(roles[["allOf"]], `[[`, character(1L), "$comment"),
    "superconfig.survival.positive-class"
  )
  validate <- jsonvalidate::json_validator(
    jsonlite::toJSON(roles, auto_unbox = TRUE, null = "null"),
    engine = "ajv"
  )
  survival <- '{"time": "days", "event": "died"}'
  accepts <- function(outcome, positive_class) {
    isTRUE(validate(paste0(
      '{"outcome": ',
      outcome,
      ', "positive_class": ',
      positive_class,
      "}"
    )))
  }
  expect_false(accepts(survival, '"yes"'))
  expect_true(accepts(survival, "null"))
  expect_true(accepts('"y"', '"yes"'))
  expect_true(accepts("null", '"yes"'))
  expect_true(isTRUE(validate(paste0('{"outcome": ', survival, "}"))))
})


test_that("role rules reject incompatible declarations and are read back", {
  declare <- function(rule, ...) {
    schema_class("BadRoles", properties = list(...), rules = list(rule))
  }
  disjoint <- function(...) {
    DisjointStrings(id = "test.disjoint", message = "Name others.", ...)
  }
  unset_with <- function(...) {
    ForbidWithAlternative(id = "test.unset", message = "Unset p.", ...)
  }
  text <- prop_string(NULL, nullable = TRUE)
  union <- prop_union(
    list(prop_string(), prop_object(SurvivalOutcomeConfig)),
    nullable = TRUE,
    description = "A name or an object."
  )
  expect_error(
    declare(disjoint(left = "x", right = "x"), x = text),
    "distinct"
  )
  expect_error(
    declare(disjoint(left = "x.y", right = "y"), y = text),
    "contain no periods"
  )
  expect_error(
    declare(disjoint(left = "x", right = "y"), x = prop_float(1), y = text),
    "@x has an unsupported type"
  )
  expect_error(
    declare(disjoint(left = "x", right = "y"), x = text, y = prop_float(1)),
    "@y has an unsupported type"
  )
  # Members are read from an object, which a string is not.
  expect_error(
    declare(
      disjoint(left = "x", left_members = "time", right = "y"),
      x = text,
      y = text
    ),
    "@x must refer to an object whose members time are"
  )
  # A member must be a declared string of the object.
  expect_no_error(declare(
    disjoint(left = "u", left_members = c("time", "event"), right = "y"),
    u = union,
    y = text
  ))
  for (member in c("status", "tuner_config")) {
    expect_error(
      declare(
        disjoint(left = "u", left_members = member, right = "y"),
        u = prop_object(
          if (member == "status") SurvivalOutcomeConfig else SuperConfigPaths,
          nullable = TRUE,
          description = "An object."
        ),
        y = text
      ),
      paste("@u must refer to an object whose members", member, "are")
    )
  }
  expect_error(
    declare(
      unset_with(property = "p", union = "u", alternative = 3L),
      p = text,
      u = union
    ),
    "existing alternative"
  )
  expect_error(
    declare(unset_with(property = "p", union = "x"), p = text, x = text),
    "existing alternative"
  )
  expect_error(
    declare(
      unset_with(property = "p", union = "u"),
      p = prop_string("a"),
      u = union
    ),
    "nullable"
  )
  for (rule in list(
    disjoint(left = "x", right = "y"),
    disjoint(left = "x", left_members = c("time", "event"), right = "y"),
    unset_with(property = "p", union = "u", alternative = 2L)
  )) {
    fields <- schema_rule_fields(rule)
    wire <- jsonlite::fromJSON(
      jsonlite::toJSON(fields, auto_unbox = TRUE),
      simplifyVector = FALSE
    )
    expect_identical(
      schema_rule_fields(schema_rule_from_fields(wire)),
      fields
    )
  }
})

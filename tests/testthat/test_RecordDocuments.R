# test_RecordDocuments.R
# ::rtemis::
# 2026- EDG rtemis.org

# Does a record rtemis *writes* validate against the schema rtemis *publishes*?
#
# `test_SchemaContract.R` asks structural questions -- does the schema have the
# right shape -- and answers them from the class alone. It never builds a
# document, so it cannot catch one that is well-shaped and still invalid. That
# question had only ever been answered downstream, in Rust, after a publish:
# `family_discriminator()` covered five of the ten families, so a record for
# any of the other five went out without its discriminator, matched no
# dispatcher branch, and was rejected by `unevaluatedProperties`.
#
# A dispatched family's document is the dispatcher's object composed with one
# leaf's, so it is validated against the two together. `jsonvalidate` resolves
# no `https://` reference, so each leaf is inlined into the dispatcher's
# `$defs` and every `then.$ref` retargeted at the inlined copy.

testthat::skip_if_not_installed("jsonvalidate")

# %% .stub_external_refs ----
# A nested config block is a document in its own right, validated by its own
# family's case below, and `jsonvalidate` resolves no `https://` reference. Its
# `$ref` becomes a bare object so the block's presence and shape still count
# without pulling in a second schema.
.stub_external_refs <- function(node) {
  if (!is.list(node)) {
    return(node)
  }
  ref <- node[["$ref"]]
  if (is.character(ref) && length(ref) == 1L && startsWith(ref, "https://")) {
    return(list(type = "object"))
  }
  lapply(node, .stub_external_refs)
}


# %% .record_bundle ----
# The dispatcher plus the one leaf the document dispatches to -- the only arm
# whose properties `unevaluatedProperties` must see evaluated. Built in process
# the way `data-raw/generate_schemas.R` builds them.
.record_bundle <- function(base, leaf, discriminator, family) {
  slug <- tolower(discriminator_value(leaf, discriminator))
  leaf_id <- paste0(
    "https://schema.rtemis.org/",
    family,
    "/",
    slug,
    "/v1/record.json"
  )
  disp <- S7_dispatcher_JSONSchema(
    classes = list(leaf),
    id = paste0("https://schema.rtemis.org/", family, "/v1/record.json"),
    discriminator = discriminator,
    base = base,
    record = TRUE,
    title = family,
    description = family,
    discriminator_description = discriminator
  )
  d <- S7_to_JSONSchema(
    leaf,
    id = leaf_id,
    title = leaf@name,
    description = leaf@name,
    base = base,
    record = TRUE,
    closed = FALSE
  )
  d[["$id"]] <- NULL
  d[["properties"]][["$schema"]] <- NULL
  d <- .stub_external_refs(d)
  # The dispatcher declares the base's shared fields, which can reference other
  # families too (an execution config's `device`); its dispatch clauses are
  # rewritten below, so only its properties are stubbed.
  disp[["properties"]] <- .stub_external_refs(disp[["properties"]])
  disp[["$defs"]] <- stats::setNames(list(d), slug)
  disp[["$id"]] <- NULL
  disp[["allOf"]] <- lapply(disp[["allOf"]], function(clause) {
    if (!is.null(clause[["then"]][["$ref"]])) {
      clause[["then"]][["$ref"]] <- paste0("#/$defs/", slug)
    }
    clause
  })
  jsonvalidate::json_validator(
    jsonlite::toJSON(disp, auto_unbox = TRUE, null = "null"),
    engine = "ajv"
  )
}


# %% .cases ----
# One built config per family. `nested_record()` is the document producer:
# `config_record()` is the leaf fragment it composes onto the discriminator and
# the base's shared fields.
.cases <- function() {
  list(
    execution = setup_SerialExecution(seed = 1L),
    execution_parallel = setup_MiraiExecution(n_workers = 2L, seed = 1L),
    execution_device = setup_SerialExecution(
      device = setup_CUDA(ids = 0:1),
      seed = 1L
    ),
    device = setup_CUDA(ids = 1L),
    clustering = setup_KMeans(k = 3L),
    clustering_nested = setup_PAMK(
      krange = 2:4,
      criterion = setup_MultiASWCriterion(n_subsets = 5L)
    ),
    pamkcriterion = setup_MultiASWCriterion(n_subsets = 5L),
    decomposition = setup_PCA(k = 2L),
    resampler = setup_KFold(3L),
    tuner = setup_GridSearch(resampler_config = setup_KFold(3L)),
    ingest = setup_DelimitedIngest(),
    partition = setup_RandomPartition(),
    conformal = setup_SplitConformal(),
    explanation = setup_SHAP(),
    hyperparameters = setup_GLM()
  )
}


testthat::test_that("every family's record validates against its own schema", {
  for (nm in names(.cases())) {
    obj <- .cases()[[nm]]
    cls <- S7_class(obj)
    base <- family_base(cls)
    discriminator <- family_discriminator(obj)
    expect_false(
      is.null(discriminator),
      info = paste0(nm, ": family has no declared discriminator.")
    )
    if (is.null(discriminator)) {
      # Report every affected family rather than stopping at the first.
      next
    }
    validator <- .record_bundle(base, cls, discriminator, tolower(base@name))
    doc <- jsonlite::toJSON(
      nested_record(obj, obj),
      auto_unbox = TRUE,
      null = "null"
    )
    # Validating against the schema is not enough on its own: a writer and a
    # schema that are short in the *same* way agree with each other. This says
    # what a record is for -- every value it carries states where it came from
    # -- and is derived from the document, not from the helpers that built it.
    #
    # Two exemptions, both structural: the discriminator is implied by the
    # variant rather than chosen, and a nested config carries an `origin` of
    # its own.
    record <- nested_record(obj, obj)
    fields <- setdiff(names(record), "origin")
    nested <- Filter(
      function(f) is.list(record[[f]]) && "origin" %in% names(record[[f]]),
      fields
    )
    # A config-valued field is a record of its own whether or not it is set
    # (an execution config's unset `device`), so the document's `origin`
    # never covers it.
    declared_configs <- names(Filter(
      function(p) !is.null(get_spec_fields(p)[["target_class"]]),
      cls@properties
    ))
    nested <- union(nested, intersect(fields, declared_configs))
    expect_setequal(
      names(record[["origin"]]),
      setdiff(fields, c(discriminator, nested))
    )

    result <- validator(doc, verbose = TRUE)
    errors <- attr(result, "errors")
    expect_true(
      isTRUE(result),
      info = paste0(
        nm,
        " (",
        cls@name,
        "): the record rtemis writes does not validate against the record ",
        "schema rtemis publishes.\n",
        if (!is.null(errors)) {
          paste(utils::head(errors[["message"]], 8), collapse = "\n")
        }
      )
    )
  }
})


testthat::test_that("every dispatched family has a record document under test", {
  # Adding a family without a case above is the omission that let
  # `ExecutionConfig` ship records with no discriminator.
  covered <- vapply(
    .cases(),
    function(obj) family_base(S7_class(obj))@name,
    character(1L)
  )
  expect_setequal(
    unique(covered),
    unname(vapply(
      schema_catalog()[["families"]],
      function(f) f[["base_class"]]@name,
      character(1L)
    ))
  )
})


testthat::test_that("a fitted model's hyperparameter records validate, run state included", {
  testthat::skip_if_not_installed("lightgbm")
  # LightGBM's `nrounds` is run state that the setup fills from
  # `force_nrounds`: the records report it as derived, and the schema permits
  # no authored origin for it.
  model <- train(
    mtcars,
    hyperparameters = setup_LightGBM(force_nrounds = 10L),
    verbosity = 0L
  )
  cls <- S7_class(model@hyperparameters)
  base <- family_base(cls)
  validator <- .record_bundle(
    base,
    cls,
    family_discriminator(model@hyperparameters),
    tolower(base@name)
  )
  as_json <- function(x) {
    jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", digits = NA)
  }
  rec <- record(model)
  for (doc in list(
    rec[["hyperparameters"]],
    rec[["folds"]][[1L]][["hyperparameters"]]
  )) {
    expect_identical(doc[["origin"]][["nrounds"]], "derived")
    expect_true(isTRUE(validator(as_json(doc))))
    doc[["origin"]][["nrounds"]] <- "user"
    expect_false(isTRUE(validator(as_json(doc))))
  }
})


testthat::test_that("the tuning block of every task validates against its schema", {
  testthat::skip_if_not_installed("rpart")
  validator <- jsonvalidate::json_validator(
    jsonlite::toJSON(
      rtemis:::tuning_schema(),
      auto_unbox = TRUE,
      null = "null"
    ),
    engine = "ajv"
  )
  binary <- droplevels(iris[51:150, ])
  survival <- survival::lung
  survival <- set_survival_outcome(
    survival[, c("age", "sex", "time", "status")] |>
      transform(status = status == 2),
    "time",
    "status"
  )
  for (x in list(mtcars, binary, survival)) {
    model <- train(
      x,
      hyperparameters = setup_CART(maxdepth = tune_over(1L, 3L)),
      tuner_config = setup_GridSearch(setup_KFold(2L, seed = 1L)),
      execution_config = setup_SerialExecution(),
      verbosity = 0L
    )
    tuning <- record(model)[["folds"]][[1L]][["tuning"]]
    as_json <- function(value) {
      jsonlite::toJSON(value, auto_unbox = TRUE, null = "null", digits = NA)
    }
    valid <- validator(as_json(tuning), verbose = TRUE)
    expect_true(isTRUE(valid), info = model@type)
    tuning[["validation"]][["other"]] <- 1
    expect_false(isTRUE(validator(as_json(tuning))), info = model@type)
  }
})


# %% Column roles ----
testthat::test_that("a written record names the columns its config names", {
  dir <- withr::local_tempdir()
  x <- cbind(w = rep(c(1, 2), 16L), mtcars)
  rownames(x) <- NULL
  csv <- file.path(dir, "training.csv")
  data.table::fwrite(x, csv)
  roles <- list(
    outcome = "mpg",
    features = c("wt", "hp", "disp"),
    weights = "w",
    hyperparameters = setup_CART(),
    execution_config = setup_SerialExecution(),
    outdir = dir,
    verbosity = 0L
  )
  configs <- list(
    do.call(setup_SuperConfig, c(dat_training_path = csv, roles)),
    do.call(setup_SuperConfigLive, c(list(dat_training = x), roles))
  )
  for (config in configs) {
    model <- train(config)
    written <- jsonlite::fromJSON(file.path(dir, "train_CART.record.json"))
    for (nm in c("outcome", "features", "weights")) {
      expect_identical(written[[nm]], roles[[nm]], info = nm)
      expect_identical(written[["origin"]][[nm]], "user", info = nm)
      expect_identical(prop(model@config, nm), roles[[nm]], info = nm)
    }
    unlink(file.path(dir, "train_CART.record.json"))
  }
  # Data passed directly has no named columns.
  direct <- train(
    x,
    hyperparameters = setup_CART(),
    execution_config = setup_SerialExecution(),
    verbosity = 0L
  )
  expect_null(record(direct)[["outcome"]])
  testthat::expect_error(
    train(
      x,
      hyperparameters = setup_CART(),
      column_roles = list(outcome = "other"),
      verbosity = 0L
    ),
    "column_roles"
  )
})

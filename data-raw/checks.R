# checks.R
# ::rtemis::
# 2026- EDG rtemis.org

# The data checks as data: what `validate_data.R` decides, written so that an
# implementation with no R can decide the same thing.
#
# This file is the **source**; `checks/v1/checks.json` is the artifact, and
# nothing but `generate_checks.R` reads what is here. The same split the
# `prop_*` factories have with JSON Schema, for the same reason: JSONLogic at
# the nesting depth these guards reach is not reviewable, and a rule nobody can
# read is a rule nobody checks.
#
# `R/validate_data.R` remains the reference implementation. These rules are
# derived from it and are checked against it by the fixture corpus; they do not
# replace it, and rtemis does not evaluate them.
#
# Three things about the shape, each of which cost a rewrite to discover:
#
# **Guards stand in for early returns.** The reference implementation
# short-circuits -- if `complete_cases` is set, the imputation and
# algorithm-tolerance checks never run. Flattened, that exclusivity has to be
# written down, because statement order is exactly what a declarative form
# loses. Every rule but `OUTCOME_MISSING` also guards on `outcome_resolvable`,
# which is the one early return that ends the whole pass.
#
# **One rule is one condition, one severity, one message.** Where the reference
# implementation appends a clause -- the sentence `DIM_P_GT_N` adds about the
# algorithm -- that is two or three rules here with disjoint guards, not one
# rule with a conditional template. It costs more rules and buys a renderer
# that only ever substitutes.
#
# **`plain` is not here and never will be.** It is authored once per code in
# `DIAGNOSTIC_PLAIN` and looked up; several rules share a code precisely so
# that there is one plain-language explanation per *kind* of problem.

# The vocabularies the reference implementation states in R, spelled into the
# rule language from the same constants, so the two cannot drift.
.array <- function(x) paste0("['", paste(x, collapse = "', '"), "']")
.pointers <- function(ops) paste0("/preprocessor_config/", ops)


# %% Bindings ----
# Evaluated once per validation, in order. A binding exists where a quantity is
# read more than once -- `min_class_n` appears in a condition, in the evidence
# and in a fix value, and three copies of one expression must agree -- or where
# naming it is what makes the rule readable.
CHECKS_LET <- list(
  # A config that designates an outcome. The `hyperparameters` block is the
  # marker: a decomposition or clustering config has none, because those
  # methods model every column jointly.
  expr("supervised", "config.hyperparameters !== null", "boolean"),
  expr("n_columns", "count(profile.columns)", "number"),
  scan(
    "column_labels",
    "profile.columns",
    select = list(label = r"[concat("'", item.name, "'")]")
  ),
  expr("last_column", 'last(profile.columns, "name")', "any"),

  # Outcome resolution, and the early return it can trigger. `named_matches`
  # reads the *given* outcome, before resolution, which is what breaks the
  # circularity: whether the pass continues cannot depend on the name the
  # convention would have supplied.
  scan("named_matches", "profile.columns", where = "item.name === outcome"),
  # A survival outcome is an object naming two columns, so it has no single
  # name: `outcome_name` is null, the rules about one outcome column do not
  # apply, and the survival rules read these bindings.
  expr("outcome_is_survival", "outcome.time !== null", "boolean"),
  scan(
    "survival_columns",
    "profile.columns",
    where = "outcome_is_survival
             and (item.name === outcome.time or item.name === outcome.event)"
  ),
  expr("n_survival_columns", "count(survival_columns)", "number"),
  expr(
    "outcome_resolvable",
    "outcome === null
     or count(named_matches) === 1
     or n_survival_columns === 2",
    "boolean"
  ),
  expr(
    "outcome_name",
    "if outcome_is_survival then null
     else if outcome !== null then outcome
     else if supervised and n_columns >= 2 then last_column
     else null",
    "any"
  ),
  # How the config's files are read. A delimited file carries no types, so this
  # is what decides whether a column of labels reaches the learner as a factor
  # or as a string rtemis cannot use. False for a config family that names no
  # path, where the data is already read and nothing is converted.
  expr("character2factor", "config.character2factor === true", "boolean"),

  scan(
    "outcome_columns",
    "profile.columns",
    where = "item.name === outcome_name"
  ),
  expr("outcome_resolved", "count(outcome_columns) === 1", "boolean"),
  expr("outcome_raw_dtype", 'first(outcome_columns, "dtype")', "any"),
  expr(
    "outcome_dtype",
    "if character2factor and outcome_raw_dtype === 'string'
     then 'categorical'
     else outcome_raw_dtype",
    "any"
  ),
  expr("outcome_n_distinct", 'first(outcome_columns, "n_distinct")', "any"),
  expr("outcome_n_missing", 'first(outcome_columns, "n_missing")', "any"),
  expr("outcome_is_categorical", "outcome_dtype === 'categorical'", "boolean"),
  expr(
    "survival_resolved",
    "outcome_is_survival and n_survival_columns === 2",
    "boolean"
  ),
  scan(
    "time_columns",
    "survival_columns",
    where = "item.name === outcome.time",
    select = list(
      dtype = "if character2factor and item.dtype === 'string'
               then 'categorical'
               else item.dtype"
    )
  ),
  scan(
    "event_columns",
    "survival_columns",
    where = "item.name === outcome.event",
    select = list(
      dtype = "if character2factor and item.dtype === 'string'
               then 'categorical'
               else item.dtype",
      n_distinct = "item.n_distinct"
    )
  ),
  expr("time_dtype", 'first(time_columns, "dtype")', "any"),
  expr("event_dtype", 'first(event_columns, "dtype")', "any"),
  expr("event_n_distinct", 'first(event_columns, "n_distinct")', "any"),
  expr("survival_n_missing", 'sum(survival_columns, "n_missing")', "number"),

  # Predictors: what the run will train on.
  #
  # Reading the config here is what makes a finding about the *run* rather than
  # about the table: without it a plan that excludes a date column still gets
  # `FEATURE_TYPE_UNSUPPORTED` for that column, which is true of the dataset and
  # false of the run -- and a finding the user can see is wrong is a finding
  # they learn to argue with.
  #
  # A pipeline document names its columns in one of two places. A supervised
  # config names them at the top level; an unsupervised one names them inside
  # the algorithm's own config, because there the selection is part of what the
  # algorithm is given. Reading only the first is what sent a clustering plan
  # naming 122 numeric columns back with `FEATURE_TYPE_UNSUPPORTED` for the date
  # column it had left out. The supervised branch returns early rather than
  # falling through, so a supervised run's own decomposition step -- which may
  # name a subset of the predictors to decompose -- is never mistaken for the
  # predictors themselves.
  expr(
    "selected_features",
    "if config.features !== null then config.features
     else if supervised then null
     else if config.clustering_config.features !== null
       then config.clustering_config.features
     else config.decomposition_config.features",
    "any"
  ),
  # Unset means something different for the two kinds of run. A supervised run
  # trains on every column but the outcome, whatever its type, and so does a
  # standalone preprocessor. A clustering or decomposition run reads a numeric
  # matrix and takes every *numeric* column: that is what the published schemas
  # say and what `cluster()` and `decomp()` resolve it to, so a column the run
  # will not read is not a feature of it. The marker is the algorithm block,
  # which is what makes the document a run of that kind.
  expr(
    "numeric_features_only",
    "supervised === false
     and (config.clustering_config !== null
          or config.decomposition_config !== null)",
    "boolean"
  ),
  # Carries the dtype the run will see rather than the one the file stores,
  # rewritten once here so every scan below reads the effective type without
  # repeating the rule. The same reason `effective_dtype()` exists on the R
  # side.
  scan(
    "features",
    "profile.columns",
    where = paste0(
      "item.name !== outcome_name
             and not (outcome_is_survival
                      and (item.name === outcome.time
                           or item.name === outcome.event))
             and (selected_features === null
                  or item.name in selected_features)
             and (selected_features !== null
                  or numeric_features_only === false
                  or item.dtype in ",
      .array(NUMERIC_DTYPES),
      ")"
    ),
    select = list(
      name = "item.name",
      dtype = "if character2factor and item.dtype === 'string'
               then 'categorical'
               else item.dtype",
      n_distinct = "item.n_distinct",
      n_missing = "item.n_missing"
    )
  ),
  expr("n_features", "count(features)", "number"),

  # The algorithm the config names. A hyperparameter *set* is a search over one
  # algorithm and names one too, but its members sit under object keys, so the
  # wildcard pointer is what reaches them.
  scan_pointers("variant_algorithms", "/hyperparameters/variants/*/algorithm"),
  expr(
    "algorithm",
    'if config.hyperparameters.algorithm !== null
     then config.hyperparameters.algorithm
     else first(variant_algorithms, "value")',
    "any"
  ),
  scan("algorithm_traits", "traits", where = "item.name === algorithm"),
  # Three-valued, and the third value is the point: null where the answer
  # belongs to the algorithm's base learners rather than to the algorithm.
  # Tested with `=== false` and `=== true` rather than by truthiness, so no
  # port-variable semantics decide a severity.
  expr(
    "allows_missing",
    'first(algorithm_traits, "handles_missing_data")',
    "any"
  ),
  expr(
    "handles_p_gt_n",
    'first(algorithm_traits, "handles_p_greater_than_n")',
    "any"
  ),
  expr(
    "does_classification",
    'first(algorithm_traits, "classification")',
    "any"
  ),
  expr("does_regression", 'first(algorithm_traits, "regression")', "any"),
  expr("does_survival", 'first(algorithm_traits, "survival")', "any"),

  # Preprocessing, read off the resolved config. A block that is absent reads
  # as null throughout, which is the same answer the reference implementation
  # gives for a NULL `PreprocessorConfig`.
  expr(
    "remove_constants",
    "config.preprocessor_config.remove_constants === true",
    "boolean"
  ),
  expr(
    "skip_missing",
    "if config.preprocessor_config === null then true
     else config.preprocessor_config.remove_constants_skip_missing === true",
    "boolean"
  ),
  expr("already_removed", "config.preprocessor_config.remove_features", "any"),
  expr(
    "already_removed_list",
    "if already_removed === null then [] else already_removed",
    "any"
  ),

  # `is_constant()` in the profile's terms, with no values to compare. Skipping
  # missing values, a column with at most one observed value never varies -- an
  # entirely missing one included. Not skipping them, a single gap makes the
  # comparison undecidable and so not constant, which is exactly one observed
  # value and nothing missing.
  scan(
    "constants",
    "features",
    where = "(if skip_missing
              then item.n_distinct <= 1
              else item.n_distinct === 1 and item.n_missing === 0)
             and not (item.name in already_removed_list)",
    select = list(
      name = "item.name",
      label = r"[concat("'", item.name, "'")]"
    )
  ),
  expr("n_constants", "count(constants)", "number"),
  expr("constant_names", 'pluck(constants, "name")', "array"),

  # Predictors `check_supervised()` refuses outright.
  scan(
    "unsupported_features",
    "features",
    where = paste0(
      "not (item.dtype in ",
      .array(SUPERVISED_FEATURE_DTYPES),
      ")"
    ),
    select = list(
      name = "item.name",
      dtype = "item.dtype",
      label = r"[concat("'", item.name, "' (", item.dtype, ")")]"
    )
  ),
  expr("n_unsupported_features", "count(unsupported_features)", "number"),

  # The width the learner is handed. A factor contributes one column per level
  # it takes -- `one_hot()` encodes every level and drops no reference -- while
  # everything else contributes one.
  scan(
    "feature_widths",
    "features",
    select = list(
      width = "if item.dtype === 'categorical' then item.n_distinct else 1"
    )
  ),
  expr("encoded_p", 'sum(feature_widths, "width")', "number"),
  scan(
    "wide_features",
    "features",
    where = "item.dtype === 'categorical' and item.n_distinct > 1"
  ),
  # A decomposition runs before the fit, so a pipeline extracting k components
  # hands the learner k features however wide the data was. Reporting the
  # encoded width there would state a number the model never sees.
  expr("decomposition_k", "config.decomposition_config.k", "any"),
  expr("decomposition_name", "config.decomposition_config.algorithm", "any"),
  expr(
    "effective_p",
    "if decomposition_k === null then encoded_p else decomposition_k",
    "any"
  ),

  # Missingness. `runs_*` credits a step only where `train()` will run
  # it: a step it rejects resolves nothing, and the gaps it was meant to remove
  # are still there.
  expr("total_missing", 'sum(profile.columns, "n_missing")', "number"),
  expr("feature_missing", 'sum(features, "n_missing")', "number"),
  scan("missing_features", "features", where = "item.n_missing > 0"),
  expr("n_features_missing", "count(missing_features)", "number"),
  scan(
    "all_missing_columns",
    "profile.columns",
    where = "item.n_distinct === 0 and item.n_missing > 0",
    select = list(
      name = "item.name",
      label = r"[concat("'", item.name, "'")]"
    )
  ),
  # No `supervised` guard: `supervisedpreprocessor` does not carry
  # `complete_cases`, so the field is absent there and the test is false on its
  # own -- the type says what a guard used to.
  expr(
    "runs_complete_cases",
    "config.preprocessor_config.complete_cases === true",
    "boolean"
  ),
  expr(
    "runs_impute",
    "config.preprocessor_config.impute === true",
    "boolean"
  ),
  # The one place the rule set knows it cannot answer. Simulating
  # `remove_cases_thres` then `remove_features_thres` needs the joint
  # missingness pattern, which a bounded profile does not carry; `train()`
  # rejects both steps, so the gap is reachable only for a standalone
  # preprocessor config. See `unevaluable` below.
  expr(
    "thresholds_set",
    "config.preprocessor_config.remove_cases_thres !== null
     or config.preprocessor_config.remove_features_thres !== null",
    "boolean"
  ),
  expr("missing_evaluable", "supervised or not thresholds_set", "boolean"),

  # Both resamplers partition the same cases and fail the same way, so both are
  # checked, and each finding's fix patches the one it is about.
  scan_pointers(
    "resamplers",
    c("/outer_resampling_config", "/tuner_config/resampler_config"),
    where = "item.value !== null"
  ),
  scan(
    "outcome_levels",
    "profile.level_counts",
    where = "item.column === outcome_name"
  ),
  expr("n_outcome_levels", "count(outcome_levels)", "number"),
  expr("min_class_n", 'min(outcome_levels, "n")', "number"),
  scan("min_classes", "outcome_levels", where = "item.n === min_class_n"),
  # The earliest level holding the minimum, which is what `which.min()` picks
  # on a tie.
  expr("min_class_level", 'first(min_classes, "level")', "any"),
  # Long form, one record per level, matching the shape `profile/r/v1` settled
  # on: an expression language iterates arrays and cannot iterate a
  # name -> count map.
  scan(
    "outcome_class_counts",
    "outcome_levels",
    select = list(level = "item.level", n = "item.n")
  )
)


# %% Rules ----
# Twenty-nine, from eighteen `new_diagnostic()` call sites in
# `R/validate_data.R`, two of which carry a conditional severity. The rest of
# the expansion is message variation: where the reference implementation
# appends a clause or joins two, that is a separate rule here with a disjoint
# guard, so every message is a constant string with slots and every renderer
# only ever substitutes.
CHECKS_RULES <- list(
  # %% OUTCOME_MISSING ----
  # The one early return that ends the whole pass: with no outcome resolved,
  # every check below would report on a column that is not there. Every other
  # rule guards on `outcome_resolvable`, which is asserted rather than trusted.
  rule(
    id = "OUTCOME_MISSING/not-a-column",
    code = "OUTCOME_MISSING",
    condition = "outcome !== null
                 and not outcome_is_survival
                 and count(named_matches) === 0",
    severity = "error",
    evidence = list(
      outcome = "outcome",
      columns = 'pluck(profile.columns, "name")'
    ),
    slots = list(column_labels = 'pluck(column_labels, "label")'),
    message = "Outcome column '{outcome}' is not in the data. Columns are: {column_labels}."
  ),
  rule(
    id = "OUTCOME_MISSING/not-two-survival-columns",
    code = "OUTCOME_MISSING",
    condition = "outcome_is_survival and n_survival_columns !== 2",
    severity = "error",
    evidence = list(
      time = "outcome.time",
      event = "outcome.event",
      columns = 'pluck(profile.columns, "name")'
    ),
    slots = list(column_labels = 'pluck(column_labels, "label")'),
    message = "A survival outcome must name two columns of the data, its time and its event; the config names '{time}' and '{event}'. Columns are: {column_labels}."
  ),

  # %% OUTCOME_TYPE_MISMATCH ----
  rule(
    id = "OUTCOME_TYPE_MISMATCH/unusable-dtype",
    code = "OUTCOME_TYPE_MISMATCH",
    applies_when = "outcome_resolvable and outcome_resolved",
    condition = paste0(
      "not (outcome_dtype in ",
      .array(SUPERVISED_OUTCOME_DTYPES),
      ")"
    ),
    severity = "error",
    evidence = list(outcome = "outcome_name", outcome_dtype = "outcome_dtype"),
    message = "Outcome '{outcome}' holds {outcome_dtype} values; rtemis requires an integer, numeric, or factor outcome. Convert it to a factor to classify, or to a number to regress."
  ),
  rule(
    id = "OUTCOME_TYPE_MISMATCH/algorithm-needs-survival",
    code = "OUTCOME_TYPE_MISMATCH",
    applies_when = paste0(
      "outcome_resolvable and outcome_resolved and (outcome_dtype in ",
      .array(SUPERVISED_OUTCOME_DTYPES),
      ")"
    ),
    condition = "does_survival === true
                 and does_classification === false
                 and does_regression === false",
    severity = "error",
    evidence = list(
      outcome = "outcome_name",
      outcome_dtype = "outcome_dtype",
      algorithm = "algorithm"
    ),
    message = "Algorithm {algorithm} needs a survival outcome, but outcome '{outcome}' is one column of {outcome_dtype} values. Name the time and event columns in `outcome`."
  ),
  # A warning, not an error: `train()` ignores `positive_class` on a numeric
  # outcome and completes, so stopping the run would reject a config that
  # works. What it costs is that the run answers the question the *data* poses
  # rather than the one the config states.
  rule(
    id = "OUTCOME_TYPE_MISMATCH/positive-class-on-numeric",
    code = "OUTCOME_TYPE_MISMATCH",
    applies_when = paste0(
      "outcome_resolvable and outcome_resolved and (outcome_dtype in ",
      .array(SUPERVISED_OUTCOME_DTYPES),
      ") and config.positive_class !== null"
    ),
    condition = "not outcome_is_categorical",
    severity = "warning",
    evidence = list(
      outcome = "outcome_name",
      outcome_dtype = "outcome_dtype",
      declared_task = "'Classification'",
      data_task = "'Regression'"
    ),
    slots = list(positive_class = "config.positive_class"),
    message = "Config declares classification (`positive_class` is '{positive_class}') but outcome '{outcome}' holds {outcome_dtype} values, which rtemis reads as regression."
  ),
  # An algorithm that performs one task says the same thing about itself. A
  # hyperparameter that merely *implies* a task -- an objective, a family -- is
  # deliberately not read: each would need its own per-algorithm mapping, and a
  # wrong reading of one would reject a config that runs.
  rule(
    id = "OUTCOME_TYPE_MISMATCH/algorithm-classifies-only",
    code = "OUTCOME_TYPE_MISMATCH",
    applies_when = paste0(
      "outcome_resolvable and outcome_resolved and (outcome_dtype in ",
      .array(SUPERVISED_OUTCOME_DTYPES),
      ") and config.positive_class === null",
      " and does_classification === true and does_regression !== true"
    ),
    condition = "not outcome_is_categorical",
    severity = "warning",
    evidence = list(
      outcome = "outcome_name",
      outcome_dtype = "outcome_dtype",
      declared_task = "'Classification'",
      data_task = "'Regression'"
    ),
    slots = list(algorithm = "algorithm"),
    message = "Config declares classification (algorithm {algorithm}) but outcome '{outcome}' holds {outcome_dtype} values, which rtemis reads as regression."
  ),
  rule(
    id = "OUTCOME_TYPE_MISMATCH/algorithm-regresses-only",
    code = "OUTCOME_TYPE_MISMATCH",
    applies_when = paste0(
      "outcome_resolvable and outcome_resolved and (outcome_dtype in ",
      .array(SUPERVISED_OUTCOME_DTYPES),
      ") and config.positive_class === null",
      " and does_regression === true and does_classification !== true"
    ),
    condition = "outcome_is_categorical",
    severity = "warning",
    evidence = list(
      outcome = "outcome_name",
      outcome_dtype = "outcome_dtype",
      declared_task = "'Regression'",
      data_task = "'Classification'"
    ),
    slots = list(algorithm = "algorithm"),
    message = "Config declares regression (algorithm {algorithm}) but outcome '{outcome}' holds {outcome_dtype} values, which rtemis reads as classification."
  ),

  # The time and event columns, each checked for what `survival_outcome()`
  # accepts. Whether every time is above 0 is not in the profile.
  rule(
    id = "OUTCOME_TYPE_MISMATCH/survival-time",
    code = "OUTCOME_TYPE_MISMATCH",
    applies_when = "outcome_resolvable and survival_resolved",
    condition = paste0("not (time_dtype in ", .array(NUMERIC_DTYPES), ")"),
    severity = "error",
    evidence = list(outcome = "outcome.time", outcome_dtype = "time_dtype"),
    message = "Time column '{outcome}' holds {outcome_dtype} values; it must hold numbers greater than 0."
  ),
  rule(
    id = "OUTCOME_TYPE_MISMATCH/survival-event",
    code = "OUTCOME_TYPE_MISMATCH",
    applies_when = "outcome_resolvable and survival_resolved",
    condition = paste0(
      "not (event_dtype in ",
      .array(SURVIVAL_EVENT_DTYPES),
      ") or event_n_distinct > 2"
    ),
    severity = "error",
    evidence = list(
      outcome = "outcome.event",
      outcome_dtype = "event_dtype",
      n_distinct = "event_n_distinct"
    ),
    message = "Event column '{outcome}' holds {n_distinct} distinct {outcome_dtype} values; it must hold true or 1 for an event and false or 0 for a censored case."
  ),
  rule(
    id = "OUTCOME_TYPE_MISMATCH/algorithm-lacks-survival",
    code = "OUTCOME_TYPE_MISMATCH",
    applies_when = "outcome_resolvable and survival_resolved",
    condition = "does_survival === false",
    severity = "error",
    evidence = list(algorithm = "algorithm"),
    message = "Algorithm {algorithm} does not support a survival outcome."
  ),

  # %% RESAMPLE_MIN_CLASS ----
  # The profile omits level counts above `PROFILE_MAX_LEVELS`, so the check
  # cannot run rather than passing. Saying so is the point: a silent skip is
  # indistinguishable from a clean result.
  rule(
    id = "RESAMPLE_MIN_CLASS/levels-not-carried",
    code = "RESAMPLE_MIN_CLASS",
    over = "resamplers",
    applies_when = "outcome_resolvable and outcome_resolved and outcome_is_categorical
                    and item.value.type in ['KFold', 'StratSub', 'StratBoot']",
    condition = "n_outcome_levels === 0",
    severity = "note",
    evidence = list(
      resampler = "item.pointer",
      type = "item.value.type",
      n_resamples = "item.value.n_resamples",
      n_levels = "outcome_n_distinct",
      max_levels = as.character(PROFILE_MAX_LEVELS)
    ),
    slots = list(outcome = "outcome_name"),
    message = "Outcome '{outcome}' has {n_levels} levels, more than the {max_levels} a profile carries counts for, so the class balance of the {type} resampler at `{resampler}` was not checked."
  ),
  # A stratified resampler puts each class into every part in the class's own
  # proportion, so a class with fewer cases than there are parts cannot reach
  # all of them. A plain bootstrap makes no promise about class balance, so
  # there is no count it fails to meet and it is not checked.
  rule(
    id = "RESAMPLE_MIN_CLASS/fewer-cases-than-resamples",
    code = "RESAMPLE_MIN_CLASS",
    over = "resamplers",
    applies_when = "outcome_resolvable and outcome_resolved and outcome_is_categorical
                    and item.value.type in ['KFold', 'StratSub', 'StratBoot']
                    and n_outcome_levels > 0",
    condition = "min_class_n < item.value.n_resamples",
    severity = "error",
    evidence = list(
      resampler = "item.pointer",
      type = "item.value.type",
      n_resamples = "item.value.n_resamples",
      min_class = "min_class_level",
      min_class_n = "min_class_n",
      class_counts = "outcome_class_counts"
    ),
    message = "Class '{min_class}' has {min_class_n} {min_class_n|case|cases} but the {type} resampler at `{resampler}` asks for {n_resamples} resamples.",
    # Fewer parts than the rarest class has cases is the one repair that needs
    # no judgment. Below two there is no fold count that works, so nothing is
    # offered rather than something that fails differently.
    fix = fix(
      when = "min_class_n >= 2",
      patch = list(op("replace", "{resampler}/n_resamples", "min_class_n"))
    )
  ),

  # %% RESAMPLE_N_ROWS ----
  rule(
    id = "RESAMPLE_N_ROWS/needs-two-rows",
    code = "RESAMPLE_N_ROWS",
    over = "resamplers",
    applies_when = "outcome_resolvable and item.value.type in ['LOOCV', 'Bootstrap']",
    condition = "profile.n_rows < 2",
    severity = "error",
    evidence = list(
      resampler = "item.pointer",
      type = "item.value.type",
      n_rows = "profile.n_rows"
    ),
    message = "The {type} resampler at `{resampler}` needs at least 2 rows; the data has {n_rows}."
  ),
  rule(
    id = "RESAMPLE_N_ROWS/survival-leave-one-out",
    code = "RESAMPLE_N_ROWS",
    over = "resamplers",
    applies_when = "outcome_resolvable and survival_resolved",
    condition = "item.value.type === 'LOOCV'",
    severity = "error",
    evidence = list(resampler = "item.pointer", type = "item.value.type"),
    message = "The {type} resampler at `{resampler}` tests on one case at a time; the metrics of a survival model need more than one case in each test set."
  ),
  rule(
    id = "RESAMPLE_N_ROWS/more-folds-than-rows",
    code = "RESAMPLE_N_ROWS",
    over = "resamplers",
    applies_when = "outcome_resolvable and item.value.type === 'KFold'",
    condition = "profile.n_rows < item.value.n_resamples",
    severity = "error",
    evidence = list(
      resampler = "item.pointer",
      type = "item.value.type",
      n_rows = "profile.n_rows",
      n_resamples = "item.value.n_resamples"
    ),
    message = "The KFold resampler at `{resampler}` asks for {n_resamples} folds but the data has {n_rows} {n_rows|row|rows}.",
    # The largest fold count that both fits the data and leaves a usable test
    # fold: any k above `n / 2` gives folds of one case, which is what the
    # warning below is about, so repairing to the row count would only trade an
    # error for a warning. Below four rows no such k exists.
    fix = fix(
      when = "profile.n_rows >= 4",
      patch = list(
        op("replace", "{resampler}/n_resamples", "div_int(profile.n_rows, 2)")
      )
    )
  ),
  # Parts that *can* be made but hold a single case: a score computed on one
  # case carries no information, and averaging such scores does not create any.
  rule(
    id = "RESAMPLE_N_ROWS/thin-test-fold",
    code = "RESAMPLE_N_ROWS",
    over = "resamplers",
    let = list(n_test = "div_int(profile.n_rows, item.value.n_resamples)"),
    applies_when = "outcome_resolvable and item.value.type === 'KFold'
                    and profile.n_rows >= item.value.n_resamples",
    condition = "n_test < 2",
    severity = "warning",
    evidence = list(
      resampler = "item.pointer",
      type = "item.value.type",
      n_rows = "profile.n_rows",
      n_resamples = "item.value.n_resamples",
      n_test = "n_test"
    ),
    message = "The KFold resampler at `{resampler}` leaves {n_test} {n_test|case|cases} per test fold ({n_rows} rows over {n_resamples} folds)."
  ),
  # StratSub and StratBoot split by fraction rather than by count.
  # `round_half_even()` is the reference implementation's `round()`, tie rule
  # included: at 5 rows and train_p 0.9 the two rules disagree, and the
  # disagreement is a warning against an error.
  rule(
    id = "RESAMPLE_N_ROWS/empty-split-side",
    code = "RESAMPLE_N_ROWS",
    over = "resamplers",
    let = list(
      n_train = "round_half_even(profile.n_rows * item.value.train_p)",
      n_test = "profile.n_rows - round_half_even(profile.n_rows * item.value.train_p)"
    ),
    applies_when = "outcome_resolvable and item.value.type in ['StratSub', 'StratBoot']",
    condition = "n_test < 1 or n_train < 2",
    severity = "error",
    evidence = list(
      resampler = "item.pointer",
      type = "item.value.type",
      n_rows = "profile.n_rows",
      train_p = "item.value.train_p",
      n_train = "n_train",
      n_test = "n_test"
    ),
    message = "The {type} resampler at `{resampler}` splits {n_rows} {n_rows|row|rows} at train_p {train_p} into {n_train} training and {n_test} test; neither side can be empty and training needs at least 2."
  ),
  rule(
    id = "RESAMPLE_N_ROWS/single-test-case",
    code = "RESAMPLE_N_ROWS",
    over = "resamplers",
    let = list(
      n_train = "round_half_even(profile.n_rows * item.value.train_p)",
      n_test = "profile.n_rows - round_half_even(profile.n_rows * item.value.train_p)"
    ),
    applies_when = "outcome_resolvable and item.value.type in ['StratSub', 'StratBoot']
                    and n_test >= 1 and n_train >= 2",
    condition = "n_test < 2",
    severity = "warning",
    evidence = list(
      resampler = "item.pointer",
      type = "item.value.type",
      n_rows = "profile.n_rows",
      train_p = "item.value.train_p",
      n_train = "n_train",
      n_test = "n_test"
    ),
    message = "The {type} resampler at `{resampler}` leaves {n_test} test case per resample ({n_rows} rows at train_p {train_p})."
  ),

  # %% FEATURE_CONSTANT ----
  # A column that never varies cannot explain a column that does. rtemis trains
  # on it regardless -- so a warning, not an error -- but the coefficient or
  # split it produces is an artifact of the column being there.
  #
  # Two rules, one message: the repair differs by whether there is a
  # preprocessor block to patch into, and a rule carries one patch.
  rule(
    id = "FEATURE_CONSTANT/no-preprocessor-block",
    code = "FEATURE_CONSTANT",
    applies_when = "outcome_resolvable and not remove_constants
                    and config.preprocessor_config === null",
    condition = "n_constants > 0",
    severity = "warning",
    evidence = list(features = "constant_names", n_features = "n_constants"),
    slots = list(feature_labels = 'pluck(constants, "label")'),
    message = "{n_features} {n_features|predictor never varies|predictors never vary}: {feature_labels}.",
    # Two operations rather than one with an object value: an expression
    # language has no object constructor, so the block is created empty and
    # filled by the operation after it. RFC 6902 applies them in order.
    fix = fix(
      patch = list(
        op(
          "add",
          "/preprocessor_config",
          lit(stats::setNames(list(), character()))
        ),
        op("add", "/preprocessor_config/remove_features", "constant_names")
      )
    )
  ),
  rule(
    id = "FEATURE_CONSTANT/existing-preprocessor-block",
    code = "FEATURE_CONSTANT",
    applies_when = "outcome_resolvable and not remove_constants
                    and config.preprocessor_config !== null",
    condition = "n_constants > 0",
    severity = "warning",
    evidence = list(features = "constant_names", n_features = "n_constants"),
    slots = list(feature_labels = 'pluck(constants, "label")'),
    message = "{n_features} {n_features|predictor never varies|predictors never vary}: {feature_labels}.",
    # The union with what the config already removes is what keeps the patch
    # from discarding that list.
    fix = fix(
      patch = list(
        op(
          "add",
          "/preprocessor_config/remove_features",
          "merge(already_removed_list, constant_names)"
        )
      )
    )
  ),

  # %% FEATURE_TYPE_UNSUPPORTED ----
  # Unconditional, which looks over-strict until you check the order:
  # The *preprocessor's* `character2factor` does not rescue this column:
  # `check_supervised()` runs before `preprocess()` in `train()`, and
  # preprocessing is fitted per fold inside resampling. `SuperConfig`'s
  # `character2factor` is a different setting and does rescue it, being applied
  # when the file is read -- which is why `features` carries the effective dtype
  # rather than the measured one.
  rule(
    id = "FEATURE_TYPE_UNSUPPORTED/not-numeric-or-factor",
    code = "FEATURE_TYPE_UNSUPPORTED",
    applies_when = "outcome_resolvable",
    condition = "n_unsupported_features > 0",
    severity = "error",
    evidence = list(
      features = 'pluck(unsupported_features, "name")',
      dtypes = 'pluck(unsupported_features, "dtype")',
      n_features = "n_unsupported_features"
    ),
    slots = list(feature_labels = 'pluck(unsupported_features, "label")'),
    message = "{n_features} {n_features|predictor is|predictors are} neither numeric nor a factor: {feature_labels}. Convert {n_features|it|each} to a factor, or a boolean to 0 and 1."
  ),

  # %% DIM_P_GT_N ----
  # Severity is the algorithm's answer, not a judgment: `p_gt_n` is false only
  # where the fit is an unregularized least squares and goes rank-deficient,
  # and those runs complete while producing aliased coefficients -- a warning
  # by the definition of the level. Everything else regularizes, selects, or
  # cannot be rank-deficient: a note.
  #
  # Six rules, from two message prefixes (encoded width, or the component count
  # a decomposition hands the learner instead) crossed with three closing
  # clauses.
  rule(
    id = "DIM_P_GT_N/encoded-rank-deficient",
    code = "DIM_P_GT_N",
    applies_when = "outcome_resolvable and n_features > 0
                    and decomposition_k === null and handles_p_gt_n === false",
    condition = "effective_p > profile.n_rows",
    severity = "warning",
    evidence = list(
      n_features = "n_features",
      encoded_p = "encoded_p",
      effective_p = "effective_p",
      n_rows = "profile.n_rows",
      categorical_features = 'pluck(wide_features, "name")',
      algorithm = "algorithm",
      algorithm_handles_p_gt_n = "handles_p_gt_n"
    ),
    message = "{n_features} {n_features|predictor encodes|predictors encode} to {effective_p} columns, more than the {n_rows} {n_rows|row|rows} available. {algorithm} fits an unregularized least squares, so the fit is rank-deficient."
  ),
  rule(
    id = "DIM_P_GT_N/encoded-algorithm-fits",
    code = "DIM_P_GT_N",
    applies_when = "outcome_resolvable and n_features > 0
                    and decomposition_k === null and handles_p_gt_n !== false
                    and algorithm !== null",
    condition = "effective_p > profile.n_rows",
    severity = "note",
    evidence = list(
      n_features = "n_features",
      encoded_p = "encoded_p",
      effective_p = "effective_p",
      n_rows = "profile.n_rows",
      categorical_features = 'pluck(wide_features, "name")',
      algorithm = "algorithm",
      algorithm_handles_p_gt_n = "handles_p_gt_n"
    ),
    message = "{n_features} {n_features|predictor encodes|predictors encode} to {effective_p} columns, more than the {n_rows} {n_rows|row|rows} available. {algorithm} fits in this regime."
  ),
  rule(
    id = "DIM_P_GT_N/encoded-no-algorithm",
    code = "DIM_P_GT_N",
    applies_when = "outcome_resolvable and n_features > 0
                    and decomposition_k === null and algorithm === null",
    condition = "effective_p > profile.n_rows",
    severity = "note",
    evidence = list(
      n_features = "n_features",
      encoded_p = "encoded_p",
      effective_p = "effective_p",
      n_rows = "profile.n_rows",
      categorical_features = 'pluck(wide_features, "name")',
      algorithm = "algorithm",
      algorithm_handles_p_gt_n = "handles_p_gt_n"
    ),
    message = "{n_features} {n_features|predictor encodes|predictors encode} to {effective_p} columns, more than the {n_rows} {n_rows|row|rows} available."
  ),
  rule(
    id = "DIM_P_GT_N/components-rank-deficient",
    code = "DIM_P_GT_N",
    applies_when = "outcome_resolvable and n_features > 0
                    and decomposition_k !== null and handles_p_gt_n === false",
    condition = "effective_p > profile.n_rows",
    severity = "warning",
    evidence = list(
      n_features = "n_features",
      encoded_p = "encoded_p",
      effective_p = "effective_p",
      n_rows = "profile.n_rows",
      categorical_features = 'pluck(wide_features, "name")',
      algorithm = "algorithm",
      algorithm_handles_p_gt_n = "handles_p_gt_n",
      decomposition = "decomposition_name",
      decomposition_k = "decomposition_k"
    ),
    message = "{decomposition} extracts {effective_p} {effective_p|component|components}, more than the {n_rows} {n_rows|row|rows} available. {algorithm} fits an unregularized least squares, so the fit is rank-deficient."
  ),
  rule(
    id = "DIM_P_GT_N/components-algorithm-fits",
    code = "DIM_P_GT_N",
    applies_when = "outcome_resolvable and n_features > 0
                    and decomposition_k !== null and handles_p_gt_n !== false
                    and algorithm !== null",
    condition = "effective_p > profile.n_rows",
    severity = "note",
    evidence = list(
      n_features = "n_features",
      encoded_p = "encoded_p",
      effective_p = "effective_p",
      n_rows = "profile.n_rows",
      categorical_features = 'pluck(wide_features, "name")',
      algorithm = "algorithm",
      algorithm_handles_p_gt_n = "handles_p_gt_n",
      decomposition = "decomposition_name",
      decomposition_k = "decomposition_k"
    ),
    message = "{decomposition} extracts {effective_p} {effective_p|component|components}, more than the {n_rows} {n_rows|row|rows} available. {algorithm} fits in this regime."
  ),
  rule(
    id = "DIM_P_GT_N/components-no-algorithm",
    code = "DIM_P_GT_N",
    applies_when = "outcome_resolvable and n_features > 0
                    and decomposition_k !== null and algorithm === null",
    condition = "effective_p > profile.n_rows",
    severity = "note",
    evidence = list(
      n_features = "n_features",
      encoded_p = "encoded_p",
      effective_p = "effective_p",
      n_rows = "profile.n_rows",
      categorical_features = 'pluck(wide_features, "name")',
      algorithm = "algorithm",
      algorithm_handles_p_gt_n = "handles_p_gt_n",
      decomposition = "decomposition_name",
      decomposition_k = "decomposition_k"
    ),
    message = "{decomposition} extracts {effective_p} {effective_p|component|components}, more than the {n_rows} {n_rows|row|rows} available."
  ),

  # %% MISSING_INCOMPATIBLE ----
  # No preprocessing option addresses a missing outcome: `preprocess()`
  # transforms features, and `check_supervised()` rejects a training set whose
  # outcome has gaps. Always an error, and it fires alongside the rules below
  # rather than instead of them.
  rule(
    id = "MISSING_INCOMPATIBLE/outcome-has-gaps",
    code = "MISSING_INCOMPATIBLE",
    applies_when = "outcome_resolvable and outcome_resolved and total_missing > 0",
    condition = "outcome_n_missing > 0",
    severity = "error",
    evidence = list(
      outcome = "outcome_name",
      n_missing = "outcome_n_missing",
      n_rows = "profile.n_rows"
    ),
    message = "Outcome '{outcome}' has {n_missing} missing {n_missing|value|values}. Preprocessing transforms features, so no setting removes them: drop those rows before training."
  ),
  rule(
    id = "MISSING_INCOMPATIBLE/survival-outcome-has-gaps",
    code = "MISSING_INCOMPATIBLE",
    applies_when = "outcome_resolvable and survival_resolved",
    condition = "survival_n_missing > 0",
    severity = "error",
    evidence = list(
      time = "outcome.time",
      event = "outcome.event",
      n_missing = "survival_n_missing",
      n_rows = "profile.n_rows"
    ),
    message = "Outcome columns '{time}' and '{event}' have {n_missing} missing {n_missing|value|values}. Preprocessing transforms features, so no setting removes them: drop those rows before training."
  ),
  rule(
    id = "MISSING_INCOMPATIBLE/complete-cases-leaves-nothing",
    code = "MISSING_INCOMPATIBLE",
    applies_when = "outcome_resolvable and total_missing > 0 and runs_complete_cases",
    condition = "profile.n_complete_cases < 2",
    severity = "error",
    evidence = list(
      n_complete = "profile.n_complete_cases",
      n_rows = "profile.n_rows"
    ),
    message = "`complete_cases` keeps rows with no gaps, and only {n_complete} of {n_rows} {n_rows|row has|rows have} none."
  ),
  rule(
    id = "MISSING_INCOMPATIBLE/nothing-to-impute-from",
    code = "MISSING_INCOMPATIBLE",
    applies_when = "outcome_resolvable and total_missing > 0
                    and not runs_complete_cases and runs_impute",
    condition = "count(all_missing_columns) > 0",
    severity = "error",
    evidence = list(
      features = 'pluck(all_missing_columns, "name")',
      impute_type = "config.preprocessor_config.impute_type"
    ),
    slots = list(feature_labels = 'pluck(all_missing_columns, "label")'),
    message = "Imputation fills gaps from the values a column does have, and {feature_labels}{features| has none.| have none.} Drop {features|it|them} before imputing."
  ),
  # Whether leftover gaps are fatal is the algorithm's own answer: an error
  # where it refuses them, a warning where the answer is not the algorithm's to
  # give (a meta learner defers to its base learners) or where none is named.
  rule(
    id = "MISSING_INCOMPATIBLE/algorithm-refuses-gaps",
    code = "MISSING_INCOMPATIBLE",
    applies_when = "outcome_resolvable and total_missing > 0
                    and not runs_complete_cases and not runs_impute
                    and missing_evaluable and allows_missing === false",
    condition = "feature_missing > 0",
    severity = "error",
    evidence = list(
      features = 'pluck(missing_features, "name")',
      n_missing = "feature_missing",
      n_features_missing = "n_features_missing",
      algorithm = "algorithm",
      algorithm_allows_missing = "allows_missing"
    ),
    message = "{algorithm} does not accept missing values, and nothing in this config removes them: {n_missing} missing {n_missing|value|values} across {n_features_missing} {n_features_missing|column|columns}. Impute, or drop the incomplete cases before training."
  ),
  rule(
    id = "MISSING_INCOMPATIBLE/tolerance-unknown",
    code = "MISSING_INCOMPATIBLE",
    applies_when = "outcome_resolvable and total_missing > 0
                    and not runs_complete_cases and not runs_impute
                    and missing_evaluable
                    and allows_missing !== false and allows_missing !== true",
    condition = "feature_missing > 0",
    severity = "warning",
    evidence = list(
      features = 'pluck(missing_features, "name")',
      n_missing = "feature_missing",
      n_features_missing = "n_features_missing",
      algorithm = "algorithm",
      algorithm_allows_missing = "allows_missing"
    ),
    message = "{n_missing} missing {n_missing|value|values} across {n_features_missing} {n_features_missing|column|columns} reach the learner unchanged; not every algorithm accepts them."
  )
)


# %% Unevaluable ----
# Where the rule set knows it cannot answer, so that an evaluator reports
# "not fully validated" rather than "clean".
#
# One entry. `remove_cases_thres` and `remove_features_thres` drop what is
# missing *above a threshold*, and whether they resolve a dataset's gaps
# depends on the joint missingness pattern: the case step changes each
# feature's missing fraction, and carrying enough to compute that costs one
# entry per feature per missing-count bucket -- unbounded exactly on wide data,
# where it matters. `train()` rejects both steps, so this is reachable only for
# a standalone preprocessor config, and the reference implementation simulates
# them against the rows.
CHECKS_UNEVALUABLE <- list(
  list(
    id = "missing-after-thresholds",
    when = "not supervised and thresholds_set and total_missing > 0",
    affects = "MISSING_INCOMPATIBLE",
    reason = paste0(
      "Whether `remove_cases_thres` and `remove_features_thres` resolve this ",
      "dataset's gaps depends on the joint missingness pattern, which a ",
      "profile does not carry. Findings for MISSING_INCOMPATIBLE are ",
      "incomplete for this config."
    )
  )
)

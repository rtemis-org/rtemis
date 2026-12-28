# 030_init.R
# ::rtemis::
# 2025- EDG rtemis.org

# References
# S7 generics: https://rconsortium.github.io/S7/articles/generics-methods.html

# %% --- S3 Classes for S7 ----------------------------------------------------------------------------
class_table <- new_S3_class("table")
class_matrix <- new_S3_class("matrix")
class_POSIXct <- new_S3_class("POSIXct")
class_data.table <- new_S3_class("data.table")
class_lgb.Booster <- new_S3_class("lgb.Booster")
class_xgb.Booster <- new_S3_class("xgb.Booster")
# All internal methods support data.frame, data.table, and tbl_df.
class_tabular <- new_union(class_data.frame, class_data.table)
# Supervised learning model classes
class_glm <- new_S3_class("glm")
class_gam <- new_S3_class("gam")
class_glmnet <- new_S3_class("glmnet")
class_cv.glmnet <- new_S3_class("cv.glmnet")
class_stepfun <- new_S3_class("stepfun") # Isotonic regression
class_rpart <- new_S3_class("rpart")
class_survreg <- new_S3_class("survreg")
class_ranger <- new_S3_class("ranger")
class_svm <- new_S3_class("svm")
class_tabnet_fit <- new_S3_class("tabnet_fit")
class_spls <- new_S3_class("spls")
class_splsda <- new_S3_class("splsda")
class_train.kknn <- new_S3_class("train.kknn")
class_bartmodel <- new_S3_class("bartmodel")
class_hal9001 <- new_S3_class("hal9001")
class_earth <- new_S3_class("earth")
class_lmtree <- new_S3_class("lmtree")
class_glmtree <- new_S3_class("glmtree")


# %% --- Generics -------------------------------------------------------------------------------------
# A generic declaring formals beyond its dispatch argument(s) calls
# `force_supplied()` before `S7_dispatch()`. See there for why.

# %% force_supplied ----
#' Force the arguments the caller supplied
#'
#' Called from an S7 generic's body, immediately before `S7_dispatch()`.
#'
#' @details
#' S7 inlines every named formal of a generic into the method call as a
#' promise. An argument whose first force happens inside the method, and which
#' raises there, leaves that promise flagged under evaluation -- and anything
#' that later walks the stack and touches it reports "promise already under
#' evaluation" instead of the real error. Capturing a backtrace does exactly
#' that, so every caught error in a testthat run reaches it.
#'
#' Forcing here raises in the generic's frame instead, where the error names
#' the argument that failed.
#'
#' Only the arguments named in the call are forced, read off `match.call()`.
#' Forcing the rest would evaluate defaults nothing asked for
#' (`setup_FutureExecution()` for a `train_` method that ignores it) and would
#' turn an omitted required formal into "argument "x" is missing, with no
#' default" before the method can raise its own error.
#'
#' This reads the calling frame, so it is only meaningful called directly from
#' the generic.
#'
#' @return NULL, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
force_supplied <- function() {
  frame <- sys.parent()
  fn <- sys.function(frame)
  supplied <- setdiff(names(match.call(fn, sys.call(frame))), "")
  env <- sys.frame(frame)
  for (nm in intersect(supplied, names(formals(fn)))) {
    get(nm, envir = env, inherits = FALSE)
  }
  invisible(NULL)
} # /rtemis::force_supplied


# %% repr ----

# %% get_varimp ----
#' Get variable importance
#'
#' @description
#' The variable importance measures a fitted model reports, or the mean
#' absolute contribution of each predictor in a `SHAP` explanation.
#'
#' @details
#' A `VariableImportance` object holds its measures by name in `@measures`.
#' Each measure states what it quantifies (`@kind`, for example split gain,
#' permutation, or coefficient), the cases it was computed on
#' (`@computed_on`), whether its values can be negative (`@signed`) or depend
#' on the units of the predictors (`@scale_dependent`), how it ranks
#' predictors (`@direction`), and what its values are for this model
#' (`@description`); `@values` holds the value for each predictor.
#' [varimp_table] combines the measures into one data.frame.
#'
#' @param x `Supervised`, `SupervisedRes` or `SHAP` object.
#' @param ... Additional arguments passed to methods.
#'
#' @return `VariableImportance` object, a list of them (one per resample) for
#'   a `SupervisedRes`, or NULL when the algorithm reports no importance.
#'
#' @author EDG
#' @export
#' @examples
#' mod <- train(iris, hyperparameters = setup_LightRF())
#' get_varimp(mod)
get_varimp <- new_generic("get_varimp", "x")


# %% inspect ----
#' Inspect rtemis object
#'
#' @param x R object to inspect.
#'
#' @return Called for side effect of printing information to console; returns character string
#' invisibly.
#'
#' @author EDG
#' @export
#' @examples
#' inspect(iris)
inspect <- new_generic("inspect", "x", function(x) {
  S7_dispatch()
}) # /rtemis::inspect


# %% preprocess ----
#' @name
#' preprocess
#'
#' @title
#' Preprocess Data
#'
#' @description
#' Preprocess data for analysis and visualization.
#'
#' @details
#' `preprocess()` preprocesses training data and learns any data-dependent values (e.g. scale
#' centers and coefficients, one-hot levels). Optional `dat_validation` and `dat_test` data are
#' preprocessed using the values learned from the training data. To apply a trained
#' `Preprocessor` to new data, use [apply_preprocessor].
#'
#' For interactive use, `config` may be omitted and [setup_Preprocessor] arguments passed
#' directly instead, e.g. `preprocess(x, scale = TRUE, center = TRUE)`. At least one
#' preprocessing parameter must be specified: `preprocess(x)` is an error.
#'
#' The preprocessed data comes back in the structure it was given -- data.frame,
#' data.table or tibble -- and the object passed in is never modified. It carries
#' no row names; case identifiers are carried in columns.
#'
#' @param x Tabular data, i.e. data.frame, data.table, or tbl_df (tibble):
#' Training set data to preprocess.
#' @param config `PreprocessorConfig`: Preprocessing configuration created by
#' [setup_Preprocessor]. May be omitted, in which case [setup_Preprocessor] arguments are
#' passed directly via `...`.
#' @param dat_validation Optional tabular data: Validation set data. Preprocessed
#' using the values learned from the training set data.
#' @param dat_test Optional tabular data: Test set data. Preprocessed using the
#' values learned from the training set data.
#' @param verbosity Integer: Verbosity level.
#' @param ... [setup_Preprocessor] arguments: Only used when `config` is not provided.
#'
#' @return `Preprocessor` object.
#'
#' @author EDG
#' @seealso [apply_preprocessor], [setup_Preprocessor]
#' @rdname preprocess
#' @export
#' @examples
#' # Setup a `Preprocessor`: this outputs a `PreprocessorConfig` object.
#' prp <- setup_Preprocessor(remove_duplicates = TRUE, scale = TRUE, center = TRUE)
#'
#' # Includes a long list of parameters
#' prp
#'
#' # Resample iris to get train and test data
#' res <- resample(iris, setup_KFold(seed = 2026))
#' iris_train <- iris[res[[1]], ]
#' iris_test <- iris[-res[[1]], ]
#'
#' # Preprocess training data
#' iris_pre <- preprocess(iris_train, prp)
#'
#' # Alternatively, for interactive use, pass `setup_Preprocessor()` arguments directly
#' iris_pre <- preprocess(iris_train, remove_duplicates = TRUE, scale = TRUE, center = TRUE)
#'
#' # Access preprocessed training data with `preprocessed()`
#' preprocessed(iris_pre)
#'
#' # Apply the same preprocessing to test data with `apply_preprocessor()`,
#' # which returns the preprocessed data directly.
#' # The scale and center values learned from the training data will be used.
#' iris_test_pre <- apply_preprocessor(iris_pre, iris_test)
preprocess <- new_generic(
  "preprocess",
  c("x", "config"),
  function(
    x,
    config,
    dat_validation = NULL,
    dat_test = NULL,
    verbosity = 1L,
    ...
  ) {
    force_supplied()
    S7_dispatch()
  }
)


# %% train_ ----
#' Generic for training supervised learning models
#'
#' @description
#' Internal S7 generic that dispatches algorithm-specific training based on
#' `Hyperparameters` class. Called by `train()`.
#'
#' @param hyperparameters `Hyperparameters` object: Algorithm-specific hyperparameters.
#' @param x tabular data: Training set.
#' @param weights Optional Numeric vector: Case weights.
#' @param dat_validation Optional tabular data: Validation set for algorithms that support early stopping.
#' @param weights_validation Optional Numeric vector: Case weights of the validation set.
#' @param verbosity Integer: Verbosity level.
#'
#' @return Named list:
#'   * `model` -- the algorithm-specific fitted model object.
#'   * `preprocessor` -- Optional `Preprocessor`: algorithm-level preprocessing
#'     (e.g. factor-to-integer for LightGBM), re-applied before predicting.
#'   * `hyperparameters` -- Optional `Hyperparameters`: returned **only** by a
#'     method that resolved values into it (LightGBM's `objective` from the
#'     outcome type, GLMNET's `lambda` from `cv.glmnet`). R copies the object
#'     into the method, so the method returns the resolved copy, which
#'     `train()` adopts when present.
#'
#' @author EDG
#' @keywords internal
#' @noRd
train_ <- new_generic(
  "train_",
  "hyperparameters",
  function(
    hyperparameters,
    x,
    weights = NULL,
    dat_validation = NULL,
    weights_validation = NULL,
    execution_config = setup_FutureExecution(),
    verbosity = 1L
  ) {
    force_supplied()
    S7_dispatch()
  }
) # /rtemis::train_


# %% predict_super ----
#' Predict from supervised learning model (internal)
#'
#' @description
#' Internal S7 generic that dispatches algorithm-specific prediction based on
#' model class.
#'
#' @param model Fitted model object.
#' @param newdata tabular data: New data for prediction.
#' @param type Character: Type of supervised learning ("Classification" or "Regression").
#' @param execution_config Optional `ExecutionConfig`: Where and with what the
#' prediction runs. A method whose backend can use threads or a device resolves
#' them with `algorithm_threads()` and `training_device()`; the rest have
#' nothing to resolve. NULL means the host's defaults. It describes the
#' prediction's machine and workload, never the ones the model was trained on.
#'
#' @details
#' `predict()` finds a method that a backend registers only while the backend's
#' namespace is loaded, which it is not where the model was read from a file or
#' fitted by a worker. Such a method calls `check_dependencies()` first, which
#' loads it.
#'
#' @return Predictions (class probabilities for classification, numeric for regression).
#'
#' @author EDG
#' @keywords internal
#' @noRd
predict_super <- new_generic(
  "predict_super",
  "model",
  function(
    model,
    newdata,
    type = NULL,
    execution_config = NULL,
    verbosity = 0L
  ) {
    force_supplied()
    S7_dispatch()
  }
) # /rtemis::predict_super


# %% survival_super ----
#' Predict from a survival model (internal)
#'
#' Internal S7 generic that dispatches algorithm-specific survival prediction
#' based on model class. Called through `predict_survival()`.
#'
#' @param model Fitted model object.
#' @param newdata tabular data: New data for prediction.
#' @param times Numeric: Increasing times to predict survival at.
#' @param execution_config Optional `ExecutionConfig`: As for `predict_super()`.
#' @param verbosity Integer: Verbosity level.
#'
#' @return `SurvivalPrediction` object. Its time unit is set by the caller.
#'
#' @author EDG
#' @keywords internal
#' @noRd
survival_super <- new_generic(
  "survival_super",
  "model",
  function(
    model,
    newdata,
    times,
    execution_config = NULL,
    verbosity = 0L
  ) {
    force_supplied()
    S7_dispatch()
  }
) # /rtemis::survival_super


# %% varimp_super ----
#' Get variable importance (internal)
#'
#' @description
#' Internal S7 generic that dispatches algorithm-specific variable importance
#' extraction based on model class.
#'
#' @param object Fitted model object.
#'
#' @return Numeric vector of variable importance scores (named by feature).
#'
#' @author EDG
#' @keywords internal
#' @noRd
varimp_super <- new_generic(
  "varimp_super",
  "model",
  function(model, ...) {
    S7_dispatch()
  }
) # /rtemis::varimp_super


# %% se_super ----
#' Get standard errors of predictions (internal)
#'
#' @description
#' Internal S7 generic for extracting standard errors from regression models.
#'
#' @param object Fitted model object.
#' @param newdata tabular data: New data for prediction.
#'
#' @return Numeric vector of standard errors.
#'
#' @author EDG
#' @keywords internal
#' @noRd
se_super <- new_generic(
  "se_super",
  "model",
  function(model, newdata) {
    force_supplied()
    S7_dispatch()
  }
)


# %% se ----
#' Standard error of the fit
#'
#' Computes standard errors of the fit for `newdata` from the fitted model,
#' after applying the model's stored preprocessing.
#'
#' @details
#' Available for GLM and GAM, which report the standard error of the linear
#' predictor, for BART, which reports the posterior standard deviation of the
#' mean function, and for LINADForest, which reports the infinitesimal
#' jackknife estimate. A multiclass GAM and every other algorithm return NULL.
#'
#' @param x `Supervised` object.
#' @param newdata tabular data: Features to compute standard errors for.
#' @param ... Additional arguments passed to methods.
#'
#' @return Numeric vector of standard errors, one per case, or NULL when the
#'   algorithm reports none.
#'
#' @author EDG
#' @export
#' @examples
#' x <- data.frame(age = rnorm(100), bmi = rnorm(100))
#' x[["y"]] <- x[["age"]] * 2 + rnorm(100, sd = 0.3)
#' mod <- train(x, hyperparameters = setup_GLM(), verbosity = 0L)
#' se(mod, features(x)[1:5, ])
se <- new_generic("se", "x", function(x, newdata, ...) {
  force_supplied()
  S7_dispatch()
})


# %% quantile_super ----
#' Predict conditional quantiles (internal)
#'
#' @description
#' Internal S7 generic dispatching on the fitted backend's class, for the
#' backends that can answer a quantile query from a model already fitted.
#'
#' A method exists only where **one** fitted object answers **every** level: a
#' quantile regression forest stores the training outcomes at its terminal
#' nodes, so it does; a gradient booster trained on the `quantile` objective
#' targets the one level it was fitted for, so a pair of levels is a pair of
#' models and belongs behind `train()` instead.
#'
#' The contract. Returns an `n x length(quantiles)` numeric matrix, columns in
#' the order `quantiles` were given. A backend that was fitted without whatever
#' it needs to answer -- Ranger without `quantreg = TRUE` -- aborts naming the
#' setting.
#'
#' @param model Fitted model object.
#' @param newdata tabular data: Cases to predict, already transformed.
#' @param quantiles Numeric (0, 1): Levels to predict, in increasing order.
#'
#' @return Numeric matrix, one row per case and one column per level.
#'
#' @author EDG
#' @keywords internal
#' @noRd
quantile_super <- new_generic(
  "quantile_super",
  "model",
  function(model, newdata, quantiles) {
    force_supplied()
    S7_dispatch()
  }
) # /rtemis::quantile_super


# %% explain_super ----
#' Compute per-case contributions (internal)
#'
#' Internal S7 generic dispatching on the fitted backend's class.
#'
#' Unlike `varimp_super()`, the method does **not** choose what to compute: the
#' estimator is resolved from the algorithm's row in `explanation_traits()` and
#' passed in. One backend class can back two algorithms warranting different
#' estimators -- LinearSVM and RadialSVM are both `e1071::svm` -- so the fitted
#' object cannot decide.
#'
#' The contract. Contributions are indexed by the columns of `newdata` **as
#' passed in**, so a method that builds its own design matrix -- `glm()` and
#' `glmnet()` expand factors through `model.matrix()` rather than through a
#' `Preprocessor` -- undoes that expansion itself. Where the expansion happened
#' upstream in a `Preprocessor`, `newdata` arrives already encoded and
#' `shap_aggregate()` undoes it.
#'
#' \describe{
#'   \item{`phi`}{Unnamed list of `n x p` numeric matrices, one per output;
#'     `explain()` labels them. One entry for regression, for survival, and for
#'     binary classification.}
#'   \item{`baseline`}{Named numeric, parallel to `phi`: `E[f(x)]`.}
#'   \item{`predicted`}{`n x k` matrix on `scale`, which `phi` and `baseline`
#'     must reconstruct.}
#'   \item{`exact`}{TRUE if these are exact Shapley values; FALSE for an
#'     estimate.}
#' }
#'
#' @param model Fitted model object.
#' @param newdata tabular data: Cases to explain, already transformed.
#' @param background Optional tabular data: Reference cases, already
#' transformed. A method needing one aborts when it is NULL.
#' @param estimator Character: Resolved estimator to compute.
#' @param perturbation Character: Resolved value function.
#' @param scale Character: Scale the contributions are additive on.
#' @param type Character: One of `SUPERVISED_TYPES`.
#' @param verbosity Integer: Verbosity level.
#'
#' @return List with `phi`, `baseline`, `predicted` and `exact`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
explain_super <- new_generic(
  "explain_super",
  "model",
  function(
    model,
    newdata,
    background,
    estimator,
    perturbation,
    scale,
    type,
    verbosity = 0L
  ) {
    force_supplied()
    S7_dispatch()
  }
) # /rtemis::explain_super


# %% explain ----
#' Explain a prediction
#'
#' Per-case explanation of a fitted model: why it predicted what it did, for
#' each case in `newdata`. Where `get_varimp()` ranks features across a whole
#' model, this attributes one prediction -- a feature can rank third overall and
#' be the entire reason for one case.
#'
#' @details
#' **`background` is what the contributions are measured against**, and most
#' estimators cannot work without one. A contribution says how far a feature
#' moved this case's prediction away from `E[f(x)]`, and that expectation is a
#' property of the background data, and the model does not store the data it
#' was trained on. Pass the training features, or a
#' representative sample of them. The exception is TreeSHAP, for CART, XGBoost,
#' and the LightGBM family, which takes its baseline from the training coverage
#' stored in the trees: it aborts when a background is passed, and every other
#' estimator aborts without one.
#'
#' Two explanations of one model against different backgrounds are not
#' comparable. The result carries a fingerprint of the background it used.
#'
#' **`config` chooses the method**, built by [setup_SHAP]:
#' `setup_SHAP(perturbation = "conditional")` picks the value function,
#' `setup_SHAP(estimator = "kernel")` overrides the estimator the algorithm
#' would otherwise get. [explanation_traits] reports which estimator applies to
#' which algorithm, whether it is exact, and why.
#'
#' A `SupervisedRes` additionally takes `type`: `"avg"` (the default) averages
#' the resamples' explanations, which decomposes the averaged prediction
#' exactly, and `"all"` returns one explanation per resample.
#'
#' The contributions plus the baseline reconstruct the prediction exactly, on
#' the scale they were computed on. For classification the exact estimators work
#' on the model's margin, **not** the probability [stats::predict()] returns:
#' probability is a nonlinear transform of the margin, so contributions do not
#' sum to it. The kernel estimator explains the predicted probability itself.
#'
#' **A survival model is explained on its risk score**, the `risk_score` of its
#' prediction, and a positive contribution raises the risk. Its unit depends on
#' the algorithm: the log hazard ratio for GLMNET, the event rate relative to
#' the whole sample for CART, the negative location of log time for AFT and
#' XGBoost, and the cumulative hazard summed over the event times for Ranger.
#' For a resampled model, `type = "all"` explains the risk score of each
#' resample, and `type = "avg"` explains the risk score of the averaged
#' prediction: the negative mean event-free time up to the last time of the
#' stored predictions, in the unit of the outcome. With more than one resample,
#' `"avg"` uses the kernel estimator for every algorithm. It then needs a
#' `background` and the 'shapr' package, takes longer than an exact estimator,
#' and does not accept `setup_SHAP(estimator = "exact")`.
#'
#' **A calibrated model is explained before calibration:** the contributions
#' plus the baseline equal the prediction of the model that was calibrated, not
#' the calibrated prediction that [stats::predict()] returns.
#'
#' Read the result with [shap_case] for one case, [shap_long] across cases,
#' [shap_by_level] for the levels of a categorical, and `get_varimp()` for
#' `mean(|phi|)` per feature.
#'
#' A SHAP value is not a causal effect. It attributes a *prediction* under the
#' model's own logic; intervening on a feature in the world does not move the
#' outcome by its attribution. Correlated features split credit between
#' themselves, and how they split it depends on the value function -- so a small
#' attribution does not show a feature to be unimportant, and this is not a
#' feature-selection criterion.
#'
#' @param x `Supervised` or `SupervisedRes` object.
#' @param newdata tabular data: Cases to explain. Predictors only, in training
#' order, as [stats::predict()] requires. For an algorithm that takes no missing
#' values in training, a missing predictor that the model's `preprocessor`
#' leaves is an error.
#' @param background Optional tabular data: Cases the contributions are measured
#' against, in the same shape as `newdata`. Required by every estimator that
#' needs `E[x]` or a reference set, which is most of them; those abort with a
#' message naming it when it is missing.
#' @param config Optional `ExplanationConfig` object: Built by [setup_SHAP].
#' NULL uses `setup_SHAP()`, which resolves the estimator per algorithm.
#' @param verbosity Integer: Verbosity level.
#' @param ... Additional arguments passed to methods, such as `type` for a
#' `SupervisedRes`.
#'
#' @return `SHAP` object, or a named list of them for a `SupervisedRes` with
#' `type = "all"`.
#'
#' @author EDG
#' @export
#' @examples
#' x <- data.frame(age = rnorm(100), bmi = rnorm(100))
#' x[["y"]] <- x[["age"]] * 2 + rnorm(100, sd = 0.3)
#' features <- x[, c("age", "bmi")]
#' mod <- train(x, hyperparameters = setup_GLM(), verbosity = 0L)
#'
#' # `background` is what the contributions are measured against.
#' contributions <- explain(
#'   mod,
#'   features[1:5, ],
#'   background = features,
#'   verbosity = 0L
#' )
#' contributions
#'
#' # Contributions plus the baseline reconstruct the prediction, exactly:
#' rowSums(contributions@phi[["outcome"]]) + contributions@baseline[, 1L]
#' predict(mod, features[1:5, ], verbosity = 0L)
#'
#' # One case, ordered the way a waterfall reads:
#' shap_case(contributions, features[1:5, ], case = 1L)
#'
#' # Which features mattered across these cases:
#' get_varimp(contributions)
#'
#' # `config` chooses the method; here, a subsampled background.
#' explain(
#'   mod,
#'   features[1:5, ],
#'   background = features,
#'   config = setup_SHAP(background_n = 50L),
#'   verbosity = 0L
#' )
explain <- new_generic(
  "explain",
  "x",
  function(x, newdata, background = NULL, config = NULL, verbosity = 1L, ...) {
    force_supplied()
    S7_dispatch()
  }
) # /rtemis::explain


# %% conformal ----
#' Conformal prediction regions
#'
#' @description
#' A prediction interval for a regression or a set of labels for a
#' classification, covering the truth with probability at least `1 - alpha`
#' under exchangeability alone -- in finite samples, for any model, including a
#' misspecified one.
#'
#' @details
#' **The guarantee is marginal.** `P(Y in C(X)) >= 1 - alpha` averages over the
#' draw of both the calibration set and the test case. It is *not* conditional:
#' 90% marginal coverage is compatible with 99% coverage on easy cases and 60%
#' on a hard subgroup. The guarantee rests on exchangeability and does not
#' hold under distribution shift.
#'
#' **Width is the quality measure; coverage is the correctness check.** A model
#' with no predictive value attains valid coverage with intervals wide enough
#' to be uninformative, so the two are read together. The region reports its widths (or
#' set sizes); `conformal_metrics()` scores coverage against outcomes the region
#' did not see.
#'
#' **Which data calibrates.** `calibration` is a tabular dataset holding the
#' predictors and the outcome, in training shape. Left NULL, a model trained
#' with `dat_test` calibrates on that split, whose residuals it already stores:
#' `train()` never fits, tunes, or early-stops on `dat_test`. Nothing else is
#' assumed clean -- a validation split may have driven early stopping, and a
#' model chosen by its test metric has used that split for selection, which
#' nothing in the object records.
#'
#' Conformal calibration is unrelated to the probability calibration
#' [calibrate] performs, and the two must not share rows. rtemis raises an
#' error where it detects shared rows.
#'
#' **Which method.** `config` NULL takes the method the object supports: split
#' conformal for a `Supervised`, CV+ for a `SupervisedRes`. See
#' [setup_SplitConformal], [setup_CVPlus] and [setup_CQR].
#'
#' @param x `Supervised` or `SupervisedRes` object.
#' @param newdata tabular data: Cases to bound. Predictors only, in training
#' order, as [stats::predict()] requires. For an algorithm that takes no missing
#' values in training, a missing predictor that the model's `preprocessor`
#' leaves is an error.
#' @param calibration Optional tabular data: Calibration cases, predictors and
#' outcome, in the shape `train()` was given. NULL uses the model's stored test
#' split where it has one.
#' @param config Optional `ConformalConfig` object: Built by
#' [setup_SplitConformal], [setup_CVPlus] or [setup_CQR]. NULL takes the method
#' the object supports.
#' @param verbosity Integer: Verbosity level.
#' @param ... Additional arguments passed to methods.
#'
#' @return `PredictionInterval` object for a regression, `PredictionSet` for a
#' classification.
#'
#' @author EDG
#' @export
#' @examples
#' x <- data.frame(age = rnorm(300), bmi = rnorm(300))
#' x[["y"]] <- x[["age"]] * 2 + rnorm(300, sd = 0.3)
#' # Three splits: one fits, one calibrates, one scores what the other two did.
#' mod <- train(
#'   x[1:200, ],
#'   dat_test = x[201:250, ],
#'   hyperparameters = setup_GLM(),
#'   verbosity = 0L
#' )
#'
#' # The stored test split calibrates; 90% intervals for five fresh cases.
#' region <- conformal(mod, x[1:5, c("age", "bmi")], verbosity = 0L)
#' region
#' region@lower
#' region@upper
#'
#' # Coverage, against outcomes nothing in the pipeline has seen.
#' held_out <- x[251:300, ]
#' conformal_metrics(
#'   conformal(mod, held_out[, c("age", "bmi")], verbosity = 0L),
#'   held_out[["y"]]
#' )
conformal <- new_generic(
  "conformal",
  "x",
  function(x, newdata, calibration = NULL, config = NULL, verbosity = 1L, ...) {
    force_supplied()
    S7_dispatch()
  }
) # /rtemis::conformal


# %% decomp_ ----
#' Generic for decomposition
#'
#' `execution_config` is where and with what the fit runs, as for `train_()`.
#' A method whose backend threads reads its count with `algorithm_threads()`;
#' which algorithms do is the `threaded` trait in `decom_algorithms`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
decomp_ <- new_generic(
  "decomp_",
  "config",
  function(config, x, execution_config = NULL, verbosity = 1L) {
    force_supplied()
    S7_dispatch()
  }
) # /rtemis::decomp_


# %% apply_decomp_ ----
#' Generic for applying a fitted decomposition to new data
#'
#' Dispatches on the `DecompositionConfig` subclass. Implemented only for
#' algorithms listed in `decom_algorithms_applicable`. `execution_config`
#' describes where the fit is applied, as for `predict_super()`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
apply_decomp_ <- new_generic(
  "apply_decomp_",
  "config",
  function(config, decom, new_data, execution_config = NULL, verbosity = 1L) {
    force_supplied()
    S7_dispatch()
  }
) # /rtemis::apply_decomp_


# %% reconstruct_ ----
#' Generic for mapping components back to input space
#'
#' Dispatches on the `DecompositionConfig` subclass. Implemented only for
#' algorithms whose `invertible` trait is TRUE in `decom_algorithms`.
#'
#' @details
#' The reconstruction must be in the units of the data as it was handed to
#' `decomp()`, so each method undoes whatever centering, scaling or
#' normalization its backend applied internally. Reconstruction error measured
#' in a backend's internal space is not comparable between two configurations
#' of the same algorithm, let alone between algorithms.
#'
#' `x` is the data being reconstructed, in input units. Methods need it only
#' when the backend's preprocessing is per-case and therefore not recoverable
#' from the components -- ICA's `row_norm`. It is required, since a caller
#' computing reconstruction error already holds `x`, and a reconstruction
#' against other cases would produce incorrect errors without warning.
#'
#' `execution_config` describes where the reconstruction runs, as for
#' `apply_decomp_()`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
reconstruct_ <- new_generic(
  "reconstruct_",
  "config",
  function(
    config,
    decom,
    transformed,
    x,
    execution_config = NULL,
    verbosity = 1L
  ) {
    force_supplied()
    S7_dispatch()
  }
) # /rtemis::reconstruct_


# %% loadings_ ----
#' Generic for the loadings of a fitted decomposition
#'
#' Dispatches on the `DecompositionConfig` subclass. Implemented only for
#' algorithms whose `linear` trait is TRUE in `decom_algorithms`.
#'
#' @details
#' A method returns the features-by-components matrix `L` such that
#' `transformed %*% t(L)` is the reconstruction in the space the backend fits
#' in: the PCA rotation, the transposed ICA mixing matrix, or the NMF basis.
#' Row and column order follow the features and the components of the fit;
#' `get_loadings()` assigns the names.
#'
#' @author EDG
#' @keywords internal
#' @noRd
loadings_ <- new_generic(
  "loadings_",
  "config",
  function(config, decom) {
    force_supplied()
    S7_dispatch()
  }
) # /rtemis::loadings_


# %% cluster_ ----
#' Generic for clustering
#'
#' `execution_config` is where and with what the fit runs, as for `train_()`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
cluster_ <- new_generic(
  "cluster_",
  "config",
  function(config, x, execution_config = NULL, verbosity = 1L) {
    force_supplied()
    S7_dispatch()
  }
) # /rtemis::cluster_


# %% cluster_membership ----
#' Generic for extracting a clustering's membership matrix
#'
#' Dispatches on the *config* class, which `cluster()` holds. The default
#' method returns NULL, so an algorithm that fits no membership matrix needs no
#' method and `cluster()` builds a `HardClustering` for it. An algorithm that
#' does fit one returns it with **column j corresponding to cluster label j**;
#' `SoftClustering`'s validator checks what it can of that, but permuting the
#' backend's columns into rtemis' order is the method's responsibility.
#'
#' @author EDG
#' @keywords internal
#' @noRd
cluster_membership <- new_generic(
  "cluster_membership",
  "config",
  function(config, clust) {
    force_supplied()
    S7_dispatch()
  }
) # /rtemis::cluster_membership


# %% assign_clusters_ ----
#' Generic for assigning new cases to a fitted clustering's clusters
#'
#' Dispatches on the *config* class, which a `Clustering` holds. The default
#' method aborts with `rtemis_unsupported_error`, so an algorithm assigns new
#' data only where it registers a method. A method returns one integer label
#' per row of `newdata`, in the label order of `Clustering@clusters`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
assign_clusters_ <- new_generic(
  "assign_clusters_",
  "config",
  function(config, clust, newdata) {
    force_supplied()
    S7_dispatch()
  }
) # /rtemis::assign_clusters_


# %% cluster_k ----
#' Generic for the number of clusters a fit produced
#'
#' Only consulted when the config does not prescribe `k`. Returns the number of
#' **fitted** clusters -- excluding a noise label, and including a cluster that
#' won no case -- which is not in general the number of distinct labels.
#'
#' The default method aborts: label counting is correct only where a backend's
#' non-noise labels enumerate its fitted clusters, so an algorithm that
#' discovers `k` defines a method stating where its count comes from.
#'
#' @author EDG
#' @keywords internal
#' @noRd
cluster_k <- new_generic(
  "cluster_k",
  "config",
  function(config, clust) {
    force_supplied()
    S7_dispatch()
  }
) # /rtemis::cluster_k


# %% desc ----
#' Short description for inline printing.
#' This is like `repr` for single-line descriptions.
#'
#' @author EDG
#' @keywords internal
#' @noRd
desc <- new_generic("desc", "x")


# %% get_metrics ----
#' Get metrics
#'
#' @description
#' The performance metrics stored on a fitted model, clustering, or
#' decomposition, for one sample.
#'
#' @details
#' A `Supervised` model stores metrics for the training sample, and for the
#' validation and test samples when [train] received `dat_validation` and
#' `dat_test`. A `SupervisedRes` model stores per-resample metrics for the
#' training and test samples of each outer resample, with their mean and
#' standard deviation. A calibrated model also stores the metrics of its
#' calibrated predictions, selected with `calibrated = TRUE`.
#'
#' A `Clustering` or `Decomposition` stores metrics for the data it was fitted
#' on, which `sample = NULL` and `sample = "training"` both select. For a
#' decomposition, [decomposition_metrics()] computes the metrics of new data.
#'
#' Requesting a sample the object does not store raises an error that names the
#' samples it does store.
#'
#' The returned object supports `$` and `[[`: for example,
#' `get_metrics(mod, "test")$rsq`.
#'
#' @param x `Supervised`, `SupervisedRes`, `Clustering`, or `Decomposition`
#'   object.
#' @param sample Optional Character \{"training", "validation", "test"\}: The
#'   sample whose metrics to return. Required for `Supervised` and
#'   `SupervisedRes` objects.
#' @param calibrated Logical: If TRUE, return the metrics of the calibrated
#'   predictions of a calibrated model.
#'
#' @return `Metrics` object for a `Supervised` model; `MetricsRes` object for a
#'   `SupervisedRes` model; `ClusteringMetrics` or `DecompositionMetrics`
#'   object, or NULL when the object holds no metrics, for a `Clustering` or
#'   `Decomposition`.
#'
#' @author EDG
#' @export
#' @examples
#' x <- data.frame(age = rnorm(100), bmi = rnorm(100))
#' x[["y"]] <- x[["age"]] * 2 + rnorm(100, sd = 0.3)
#' mod <- train(
#'   x[1:80, ],
#'   dat_test = x[81:100, ],
#'   hyperparameters = setup_GLM(),
#'   verbosity = 0L
#' )
#' get_metrics(mod, "training")
#' get_metrics(mod, "test")$rsq
get_metrics <- new_generic(
  "get_metrics",
  "x",
  function(x, sample = NULL, calibrated = FALSE) {
    force_supplied()
    S7_dispatch()
  }
)


# %% get_predictions ----
#' Get predictions
#'
#' @description
#' The true and predicted values stored on a fitted supervised model, with the
#' predicted class probabilities of a classifier, one row per case.
#'
#' @details
#' A `Supervised` model stores predictions for the training sample, and for the
#' validation and test samples when [train] received `dat_validation` and
#' `dat_test`. A `SupervisedRes` model stores the training and test
#' predictions of each outer resample. The training predictions are the model's
#' fitted values, [stats::fitted()]. A calibrated model also stores its
#' calibrated predictions, selected with `calibrated = TRUE`.
#'
#' [calibrate] fits the calibration model of each outer resample of a
#' `SupervisedRes` model with resampling, on the test predictions of that outer
#' resample. With `calibrated = TRUE`, the test sample holds the cases each of
#' these fits left out, and the training sample the cases it was fitted on, so
#' a case is in the training sample once per fit it entered. The rows follow the
#' resamples of the calibration, an order other than that of the uncalibrated
#' predictions.
#'
#' `sample = NULL` returns every stored sample, stacked in the order training,
#' validation, test. The samples are the same ones [get_metrics()] stores
#' metrics for. Requesting a sample the model does not store raises an error
#' that names the samples it does store.
#'
#' @param x `Supervised` or `SupervisedRes` object.
#' @param sample Optional Character \{"training", "validation", "test"\}: The
#'   sample whose predictions to return.
#' @param calibrated Logical: If TRUE, return the calibrated predictions of a
#'   calibrated model.
#'
#' @return data.table with one row per case of each selected sample and the
#'   columns `sample`; `resample`, the outer resample identifier, for a
#'   `SupervisedRes` model; `true`; `predicted`; and, for a classifier, one
#'   `prob_<class>` column per stored probability column: the positive class of
#'   a binary classifier, every class of a multiclass one. A survival model has
#'   `time`, `event`, `risk_score`, and `median_time` in place of `true` and
#'   `predicted`.
#'
#' @author EDG
#' @export
#' @examplesIf requireNamespace("rpart", quietly = TRUE)
#' mod <- train(
#'   iris[1:120, ],
#'   dat_test = iris[121:150, ],
#'   hyperparameters = setup_CART(),
#'   verbosity = 0L
#' )
#' head(get_predictions(mod, "test"))
get_predictions <- new_generic(
  "get_predictions",
  "x",
  function(x, sample = NULL, calibrated = FALSE) {
    force_supplied()
    S7_dispatch()
  }
)


# %% get_metric ----
#' Get metric
#'
#' @author EDG
#' @keywords internal
#' @noRd
get_metric <- new_generic("get_metric", "x")


# %% validate_hyperparameters ----
#' Check hyperparameters given training data
#'
#' @description
#' Internal S7 generic for algorithm-specific hyperparameter constraints that
#' can only be checked once the data is known - e.g. Ranger's `mtry` cannot
#' exceed the number of features. Bounds, types, and enums are enforced by the
#' `prop_*` validators at construction; this generic covers only what depends
#' on `x`.
#'
#' Called by [train] before any tuning or resampling, so an invalid search
#' space fails before any grid cell runs, and again immediately before
#' `train_()` on the resolved hyperparameters, where the feature count reflects
#' any preprocessing and decomposition.
#'
#' Tunable hyperparameters hold a *vector* of search values at the first call
#' site, so methods must validate every element (`any(...)`, not `>`).
#'
#' The default method (on `Hyperparameters`, in 070_Hyperparameters.R) checks
#' every property declaring a `data_bound`, so most algorithms need no method of
#' their own. Write one only for a constraint the `data_bound` vocabulary cannot
#' express, and call `check_data_bounds()` from it so the declarative checks
#' still run.
#'
#' @param hyperparameters `Hyperparameters`: Hyperparameters to check.
#' @param x tabular data: Training data.
#'
#' @return `hyperparameters`, invisibly. Throws if a constraint is violated.
#'
#' @author EDG
#' @keywords internal
#' @noRd
validate_hyperparameters <- new_generic(
  "validate_hyperparameters",
  "hyperparameters",
  function(hyperparameters, x) {
    force_supplied()
    S7_dispatch()
  }
) # /rtemis::validate_hyperparameters


# %% get_learning_curve ----
#' Learning curve of a fitted model
#'
#' @description
#' The loss recorded at every step of training, as data:
#' one row per step, with the training and validation loss where the algorithm
#' records them.
#'
#' Returns NULL for an algorithm that records no learning curve, so it is safe
#' to call on any model.
#'
#' @param x `Supervised` object.
#' @param ... Additional arguments passed to methods.
#'
#' @return data.frame with columns `iteration`, `loss_training` and
#' `loss_validation`, carrying attributes `unit` and `selected`; or NULL.
#'
#' @author EDG
#' @export
#' @examplesIf interactive()
#' dat <- set_outcome(iris[, 1:4], "Sepal.Length")
#' mod <- train(
#'   dat[1:100, ],
#'   dat_validation = dat[101:150, ],
#'   hyperparameters = setup_LINAD(max_leaves = 12L)
#' )
#' get_learning_curve(mod)
#'
#' @seealso [plot_learning], which draws it
get_learning_curve <- new_generic("get_learning_curve", "x")


# %% learning_curve_super ----
#' Learning curve of a fitted model object
#'
#' The per-algorithm half of [get_learning_curve]: dispatches on the fitted
#' model class and returns the curve in one shape whatever the algorithm's own
#' unit of progress is. A missing method means the algorithm records no curve,
#' which `get_learning_curve()` reports as NULL.
#'
#' @param model Fitted model object.
#'
#' @return data.frame with `iteration`, `loss_training` and `loss_validation`,
#' carrying `unit` and `selected` attributes.
#'
#' @author EDG
#' @keywords internal
#' @noRd
learning_curve_super <- new_generic(
  "learning_curve_super",
  "model",
  function(model) {
    force_supplied()
    S7_dispatch()
  }
)


# %% describe ----
#' Describe object
#'
#' @param x R object to describe. See method documentation for supported classes.
#' @param verbosity Integer: Verbosity level.
#' @param ... Additional arguments passed to methods.
#'
#' @return Character, invisibly.
#'
#' @details
#' Extra arguments for `factor` method:
#' - `max_n`: Integer: Return counts for up to this many levels.
#' - `return_ordered`: Logical: If TRUE, return levels ordered by count, otherwise return in level order.
#' - `verbosity`: Integer: Verbosity level.
#'
#' @author EDG
#' @export
#' @examples
#' # --- For `Supervised` objects ---
#' species_cart <- train(iris, hyperparameters = setup_CART())
#' describe(species_cart)
#'
#' # --- For `SupervisedRes` objects ---
#' mod <- train(
#'   iris,
#'   hyperparameters = setup_CART(),
#'   outer_resampling_config = setup_KFold(n_resamples = 3L)
#' )
#' describe(mod)
#'
#' # --- For factors ---
#' # Small number of levels
#' describe(iris[["Species"]])
#'
#' # Large number of levels: show top n by count
#' x <- factor(sample(letters, 1000, TRUE))
#' describe(x)
#' describe(x, 3)
#' describe(x, 3, return_ordered = FALSE)
describe <- new_generic("describe", "x", function(x, verbosity = 1L, ...) {
  force_supplied()
  S7_dispatch()
})


# %% review ----
#' Review a trained supervised model
#'
#' @description
#' Assess a trained model: whether its evaluation can be trusted given the
#' sample size and the number of predictors, whether it performs better than a
#' baseline that ignores the predictors, and whether it overfits. The review
#' is deterministic: it draws no random numbers.
#'
#' @details
#' The review holds every value it rests on: `@sample` (sample sizes, input predictors and the columns the
#' learner received), `@class_counts`, `@performance` (one row per metric:
#' training, test, training minus test, the spread over resamples, and the
#' test interval or pooled value), `@baseline` (one row per comparison with a
#' reference that ignores the predictors, naming the reference and the method)
#' and `@tuning` (tuned hyperparameters against their search range). Its
#' findings state what it observes. Printing shows a summary: one row per
#' metric -- mean (SD) over resamples for a resampled model -- the baseline
#' comparisons, the findings and the limitations.
#'
#' **Single split.** The test cases are independent of the fitted model, so
#' the review computes confidence intervals and two-sided comparisons at
#' `confidence_level`. Accuracy is compared with always predicting the most
#' common training class by the exact McNemar test, which pairs the two
#' predictors' results case by case. Balanced accuracy and AUC are compared
#' with their chance levels (1/K, 0.5) through their intervals:
#' per-class binomial variances for balanced accuracy, the DeLong method for
#' AUC. The Brier score, MSE, and MAE are compared with a constant baseline
#' (training proportion, training mean) through a paired t interval of the
#' per-case loss reduction; the skill score is reported as a point estimate.
#' An interval that cannot be computed -- too few cases, a class absent from
#' the test set, an AUC of 0 or 1 -- is left unset and no verdict is made from
#' it. A training value of the headline metric (balanced accuracy, or mean
#' squared error for regression) outside its test interval is reported as a
#' diagnostic sign of possible overfitting; it is not a test of the
#' train-test difference.
#'
#' **Survival models.** The headline metric is the integrated Brier score. It is
#' compared with giving every case the Kaplan-Meier curve of the training cases,
#' at the same times and with the same censoring weights, through a paired t
#' interval of the per-case loss reduction. Concordance is compared with 0.5
#' through its interval, a normal approximation with the infinitesimal jackknife
#' standard error. The lower bound of the score is limited to 0 and the interval
#' of concordance to \[0, 1\]. Both intervals describe the fitted model, given
#' the censoring distribution estimated from the training cases. `@class_counts` has the cases
#' with the event and the censored cases, and the cases-per-predictor check
#' counts the training cases with the event. See [survival_metrics] for both
#' metrics.
#'
#' **Resampled models.** Resamples share training cases, so their test
#' results are dependent, and the review makes no interval or test from them.
#' Every metric is reported as its mean and standard deviation over the outer
#' resamples, each baseline is fit to the training data of its resample, and
#' the review counts the resamples in which the model beat its baseline. When
#' every case is tested once, as with k-fold resampling, pooled out-of-sample
#' values are reported as descriptions for metrics that average over cases;
#' AUC and concordance are not pooled, since they would rank scores from
#' different fitted models together, nor is the integrated Brier score of
#' resamples that end at different times.
#'
#' **Calibrated models.** The review of a model returned by [calibrate]
#' describes its uncalibrated predictions.
#'
#' A tuned hyperparameter selected at the edge of the values searched is
#' reported, since a better value may lie beyond it.
#'
#' The cases-per-predictor check counts the columns the learner received,
#' after preprocessing and decomposition. Its threshold is a rule of thumb from
#' logistic and proportional hazards regression (events per variable; see
#' References), reported for context.
#'
#' Preprocessing, decomposition, and tuning inside `train()` are fitted on the
#' training cases of each split and only applied to its test cases. Steps
#' taken before the data is passed to `train()` -- selecting predictors or
#' transforming cases using all the data, or choosing among models by their
#' test performance -- can bias evaluation, and the fitted model cannot show
#' whether they happened. Performance metrics also cannot establish whether a
#' model is useful. Every review states both.
#'
#' Print the result to read it; [write_text] writes it as Markdown.
#'
#' @param x `Supervised` or `SupervisedRes` object: A trained model, as returned
#'   by [train].
#' @param confidence_level Optional Numeric (0, 1): Confidence level of every
#'   interval. NULL uses 0.95.
#' @param min_cases_per_predictor Optional Numeric (0, Inf): Training cases per
#'   learner column -- minority-class cases for classification, cases with the
#'   event for survival -- below which the review notes a shortfall. NULL uses
#'   10, an events-per-variable rule of thumb from logistic regression (see
#'   References).
#' @param ... Not used.
#'
#' @return `SupervisedReview` object, whose tables are data.frames.
#'
#' @references
#' Clopper CJ, Pearson ES (1934). The use of confidence or fiducial limits
#' illustrated in the case of the binomial. Biometrika, 26(4), 404-413.
#'
#' DeLong ER, DeLong DM, Clarke-Pearson DL (1988). Comparing the areas under
#' two or more correlated receiver operating characteristic curves: a
#' nonparametric approach. Biometrics, 44(3), 837-845.
#'
#' Gerds TA, Schumacher M (2006). Consistent estimation of the expected Brier
#' score in general survival models with right-censored event times. Biometrical
#' Journal, 48(6), 1029-1040.
#'
#' McNemar Q (1947). Note on the sampling error of the difference between
#' correlated proportions or percentages. Psychometrika, 12(2), 153-157.
#'
#' Peduzzi P, Concato J, Feinstein AR, Holford TR (1995). Importance of events
#' per independent variable in proportional hazards regression analysis II.
#' Accuracy and precision of regression estimates. Journal of Clinical
#' Epidemiology, 48(12), 1503-1510.
#'
#' Peduzzi P, Concato J, Kemper E, Holford TR, Feinstein AR (1996). A
#' simulation study of the number of events per variable in logistic regression
#' analysis. Journal of Clinical Epidemiology, 49(12), 1373-1379.
#'
#' Uno H, Cai T, Pencina MJ, D'Agostino RB, Wei LJ (2011). On the C-statistics
#' for evaluating overall adequacy of risk prediction procedures with censored
#' survival data. Statistics in Medicine, 30(10), 1105-1117.
#'
#' @author EDG
#' @export
#'
#' @examples
#' idx <- c(1:40, 51:90, 101:140)
#' mod <- train(
#'   iris[idx, ],
#'   dat_test = iris[-idx, ],
#'   hyperparameters = setup_CART(),
#'   verbosity = 0L
#' )
#' review(mod)
#'
#' # Resampled
#' mod_res <- train(
#'   iris,
#'   hyperparameters = setup_CART(),
#'   outer_resampling_config = setup_KFold(5L),
#'   verbosity = 0L
#' )
#' review(mod_res)
review <- new_generic(
  "review",
  "x",
  function(
    x,
    confidence_level = NULL,
    min_cases_per_predictor = NULL,
    ...
  ) {
    force_supplied()
    S7_dispatch()
  }
)


# %% ai_review ----
#' Write an assessment of a model review with a language model
#'
#' @description
#' Ask a language model to write a summary, an evaluation, next steps and
#' caveats from a [review] of a trained supervised model. Every statement cites
#' the codes of the review findings it rests on, and the result keeps the
#' review and a record of how the text was produced.
#'
#' @details
#' The model receives the review as JSON and, if given, `context`: the
#' question the model addresses, the costs of different errors, how its
#' predictions will be used. It never receives the data. Without context, the
#' assessment states that usefulness cannot be judged.
#'
#' The model answers in a declared structure whose codes are restricted to the
#' review's findings, and the answer is checked: an answer that does not match
#' the structure, or cites a code that is not a finding of the review, is an
#' error. The returned object records the model, the provider, the
#' temperature, the full prompt, a SHA-256 hash of the review sent and the
#' time, so the assessment can be audited and, as far as the model allows,
#' reproduced.
#'
#' The written assessment is an interpretation of the review, which remains
#' the evidence; read them together. [write_text] writes both as Markdown.
#'
#' Requires the `rtemis.llm` package and access to a model.
#'
#' @param x `SupervisedReview`, `Supervised` or `SupervisedRes` object: A
#'   review, or a trained model to review with default settings.
#' @param llm `rtemis.llm` `LLM` or `Agent` object: The model to write the
#'   assessment, for example from `rtemis.llm::create_Ollama()` or
#'   `rtemis.llm::create_Anthropic()`.
#' @param context Optional Character: Domain context for the assessment.
#' @param temperature Optional Numeric [0, Inf): Sampling temperature for this
#'   call. NULL uses the model's own setting.
#' @param verbosity Integer: Verbosity level.
#' @param ... Not used.
#'
#' @return `AISupervisedReview` object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' \dontrun{
#' # Requires a running Ollama server with the model pulled.
#' mod <- train(
#'   iris,
#'   hyperparameters = setup_CART(),
#'   outer_resampling_config = setup_KFold(5L),
#'   verbosity = 0L
#' )
#' llm <- rtemis.llm::create_Ollama(model_name = "gemma4:e4b")
#' ai_review(
#'   mod,
#'   llm = llm,
#'   context = "Teaching example; no decisions depend on the predictions."
#' )
#' }
ai_review <- new_generic(
  "ai_review",
  "x",
  function(
    x,
    llm,
    context = NULL,
    temperature = NULL,
    verbosity = 1L,
    ...
  ) {
    force_supplied()
    S7_dispatch()
  }
)


# %% writeup ----
#' Write the Methods and Results sections for a trained model
#'
#' @description
#' Describe a trained supervised model as the Methods and Results sections of
#' a paper: the data, preprocessing, algorithm with its settings, tuning, evaluation
#' design, performance measures, statistical methods, and software, then
#' the sample, performance with its uncertainty, the comparison with a
#' baseline, and the hyperparameters tuning selected.
#'
#' Two tables report the hyperparameters. The main table lists the algorithm's
#' primary hyperparameters, every hyperparameter that was tuned or specified,
#' and the values selected during fitting (such as a number of boosting rounds
#' chosen by early stopping); the supplementary table lists every
#' hyperparameter that applied to the fit, its value, how it was chosen and the
#' values tuning evaluated. A hyperparameter left unset is reported with what
#' that means for the fit. `@hyperparameters` holds the rows of both tables.
#'
#' @details
#' The text is assembled from the model and its [review], so it states only
#' what rtemis recorded. Every number in the text is read from the model or
#' the review: the returned object holds each one in `@values` with the path of
#' the field it came from, and the paragraphs in `@sections` are templates in
#' which each number is a `{key}` token naming a row of `@values`. Statistical
#' methods are those `review()` used, cited in `@references` together with R,
#' rtemis and the packages that fitted the model, at the versions recorded
#' when the model was trained.
#'
#' For a survival model, the text also states how the risk score and the
#' survival curve arise, the times of the predictions and the last time scored,
#' the number of events and of censored cases, the range of the observed times,
#' and the median follow-up by the reverse Kaplan-Meier method (Schemper and
#' Smith, 1996), where the events at a time precede the cases censored then.
#'
#' For a model returned by [calibrate], the text describes the uncalibrated
#' predictions, and `@not_reported` states that.
#'
#' A Methods section also states the source of the data, the study design,
#' how the outcome and predictors were measured, and anything done to the data
#' before it was passed to rtemis. The model does not record these, so the
#' writeup lists them in `@not_reported` for the author to add.
#'
#' Print the result to read it; [write_text] writes it as Markdown.
#'
#' @param x `Supervised` or `SupervisedRes` object: A trained model, as
#'   returned by [train].
#' @param confidence_level Optional Numeric (0, 1): Confidence level of the
#'   intervals of a single-split model. NULL uses 0.95.
#' @param include_hyperparameters Optional Character: Hyperparameters the main
#'   hyperparameter table lists in place of the algorithm's primary
#'   hyperparameters, beside those that were tuned or specified and the values
#'   selected during fitting. NULL uses the primary hyperparameters;
#'   `character(0)` adds none.
#' @param ... Not used.
#'
#' @return `SupervisedWriteup` object.
#'
#' @references
#' Clopper CJ, Pearson ES (1934). The use of confidence or fiducial limits
#' illustrated in the case of the binomial. Biometrika, 26(4), 404-413.
#'
#' DeLong ER, DeLong DM, Clarke-Pearson DL (1988). Comparing the areas under
#' two or more correlated receiver operating characteristic curves: a
#' nonparametric approach. Biometrics, 44(3), 837-845.
#'
#' McNemar Q (1947). Note on the sampling error of the difference between
#' correlated proportions or percentages. Psychometrika, 12(2), 153-157.
#'
#' Schemper M, Smith TL (1996). A note on quantifying follow-up in studies of
#' failure time. Controlled Clinical Trials, 17(4), 343-346.
#'
#' @author EDG
#' @export
#'
#' @examples
#' idx <- c(1:40, 51:90, 101:140)
#' mod <- train(
#'   iris[idx, ],
#'   dat_test = iris[-idx, ],
#'   hyperparameters = setup_CART(),
#'   verbosity = 0L
#' )
#' writeup(mod)
#'
#' # Resampled
#' mod_res <- train(
#'   iris,
#'   hyperparameters = setup_CART(),
#'   outer_resampling_config = setup_KFold(5L),
#'   verbosity = 0L
#' )
#' writeup(mod_res)
writeup <- new_generic(
  "writeup",
  "x",
  function(x, confidence_level = NULL, include_hyperparameters = NULL, ...) {
    force_supplied()
    S7_dispatch()
  }
)

# %% get_hyperparams_need_tuning ----
#' Get hyperparameters that need tuning.
#'
#' @return Character vector of hyperparameter names that need tuning.
#'
#' @author EDG
#' @keywords internal
#' @noRd
get_hyperparams_need_tuning <- new_generic("get_hyperparams_need_tuning", "x")


# %% tuning_grid ----
#' Tuning grid of a Hyperparameters object
#'
#' @description
#' The set of hyperparameter combinations a grid search would fit, one per row.
#' Derived from the object, so it can be inspected before `train()` is called.
#'
#' @details
#' The grid is the cross product of the search values, reduced by two rules:
#'
#' * A hyperparameter that declares it applies only under certain values of
#'   another is set to `NA` -- meaning "left unset for this fit" -- in the rows
#'   that do not meet them. `reduce_basis` applies only at `smoothness_orders`
#'   of 0, so a search over both drops it from the higher-order rows.
#' * Rows that become identical once that is done are collapsed, so a
#'   combination is never fit, scored, and ranked twice.
#'
#' An unset hyperparameter that the backend selects in each fit, such as the
#' `lambda` of `setup_GLMNET()` or the `nrounds` of `setup_LightGBM()`, holds
#' `NA` of its declared type, and the logical column `.pending_<name>` is
#' `TRUE` in its rows. The search replaces those values with the aggregate of
#' the values selected in the fits of each row.
#'
#' `tune_GridSearch()` fits exactly these rows, so what this prints is what will
#' run.
#'
#' @param x `Hyperparameters` object.
#'
#' @return data.frame with one row per combination and one column per searched
#'   hyperparameter, plus one `.pending_<name>` column per hyperparameter left
#'   to the backend, or NULL if nothing needs tuning.
#'
#' @author EDG
#' @export
#' @examples
#' # reduce_basis applies only at smoothness order 0, so the six combinations
#' # of the cross product reduce to four.
#' tuning_grid(
#'   setup_HAL(
#'     smoothness_orders = tune_over(0L, 1L, 2L),
#'     reduce_basis = tune_over(0.1, 0.5)
#'   )
#' )
tuning_grid <- new_generic("tuning_grid", "x", function(x) {
  S7_dispatch()
})


# %% get_hyperparams ----
#' Get hyperparameters.
#'
#' @author EDG
#' @keywords internal
#' @noRd
get_hyperparams <- new_generic("get_hyperparams", c("x", "param_names"))


# %% extract_rules ----
#' Extract rules from a model.
#'
#' @author EDG
#' @keywords internal
#' @noRd
extract_rules <- new_generic("extract_rules", "x")


# %% get_factor_levels ----
#' @name get_factor_levels
#'
#' @title
#' Get factor levels from data.frame or similar
#'
#' @usage
#' get_factor_levels(x)
#'
#' @param x tabular data.
#'
#' @return Named list of factor levels. Names correspond to column names.
#'
#' @author EDG
#' @keywords internal
#' @noRd
get_factor_levels <- new_generic(
  "get_factor_levels",
  "x",
  function(x) S7_dispatch()
)

method(get_factor_levels, class_data.frame) <- function(x) {
  factor_index <- which(sapply(x, is.factor))
  lapply(x[, factor_index, drop = FALSE], levels)
}

method(get_factor_levels, class_data.table) <- function(x) {
  factor_index <- which(sapply(x, is.factor))
  lapply(x[, factor_index, with = FALSE], levels)
}


# %% to_html ----
#' Convert to HTML
#'
#' @author EDG
#' @keywords internal
#' @noRd
to_html <- new_generic("to_html", "x")


# %% to_json ----
#' Convert to JSON-serializable list
#'
#' Convert an rtemis S7 object to a named list suitable for
#' `jsonlite::toJSON(auto_unbox = TRUE)`. Used by the rtemislive backend
#' to send structured results to the browser frontend without scraping
#' R console output.
#'
#' The output carries only what the object's schema declares. Every results
#' schema is `additionalProperties: false`, so a key the schema does not name
#' makes the document invalid against the contract it is published under.
#'
#' The default method walks the class's *published* properties (see
#' `prop_published()`), recursing into S7-typed properties and passing through
#' primitive properties as-is. A computed view or an R-only value is omitted:
#' the first is recoverable from what is published, and the second has no wire
#' form at all, so emitting either would put a value on the wire that no schema
#' declares. Per-class methods override the default, for example to exclude
#' properties for size.
#'
#' @param x rtemis S7 object.
#' @param ... Additional arguments passed to method.
#'
#' @return Named list. Pass through `jsonlite::toJSON(auto_unbox = TRUE)`
#' for serialization.
#'
#' @author EDG
#' @keywords internal
#' @export
#' @examples
#' to_json(check_data(iris))
to_json <- new_generic("to_json", "x")


# %% to_json default ----
#' @name to_json
#' @keywords internal
#' @noRd
method(to_json, S7_object) <- function(x, ...) {
  # Read one property at a time, so an omitted computed property's getter is
  # never evaluated.
  nms <- published_prop_names(S7_class(x))
  body <- lapply(nms, function(nm) .to_json_value(prop(x, nm)))
  names(body) <- nms
  body
} # /rtemis::to_json.S7_object


#' Recursively convert a value to a JSON-serializable form
#'
#' Handles the common composite shapes encountered when walking S7 props:
#' nested S7 objects (recurse via the generic), lists that may *contain*
#' S7 objects (recurse element-wise), and primitives / data.frames
#' (pass through -- jsonlite supports them natively).
#'
#' @param v Value from an S7 property.
#'
#' @return JSON-serializable value.
#'
#' @author EDG
#' @keywords internal
#' @noRd
.to_json_value <- function(v) {
  if (is.null(v)) {
    return(NULL)
  }
  if (S7_inherits(v)) {
    return(to_json(v))
  }
  # data.frame / data.table are list-like but jsonlite handles them natively.
  if (is.list(v) && !is.data.frame(v)) {
    return(lapply(v, .to_json_value))
  }
  v
} # /rtemis::.to_json_value


# %% to_markdown ----
#' Render a report as Markdown
#'
#' Render a writeup, review, or AI review as Markdown, the text [write_text]
#' writes to a file and rtemislive displays. Top-level sections are `##`
#' headings, so the text can be placed under a title of the reader's choosing.
#'
#' @param x `SupervisedWriteup`, `SupervisedReview` or `AISupervisedReview`
#'   object.
#' @param ... Not used.
#'
#' @return Character scalar ending in a newline.
#'
#' @author EDG
#' @keywords internal
#' @export
#' @examples
#' idx <- c(1:40, 51:90, 101:140)
#' mod <- train(
#'   iris[idx, ],
#'   dat_test = iris[-idx, ],
#'   hyperparameters = setup_CART(),
#'   verbosity = 0L
#' )
#' cat(to_markdown(review(mod)))
to_markdown <- new_generic("to_markdown", "x")


# %% inc ----
#' Select (include) columns by character or numeric vector.
#'
#' @param x tabular data.
#' @param idx Character or numeric vector: Column names or indices to include.
#'
#' @return data.frame, tibble, or data.table.
#'
#' @author EDG
#' @export
#' @examples
#' inc(iris, c(3, 4)) |> head()
#' inc(iris, c("Sepal.Length", "Species")) |> head()
inc <- new_generic("inc", "x", function(x, idx) {
  force_supplied()
  S7_dispatch()
})


# %% exc ----
#' Exclude columns by character or numeric vector.
#'
#' @param x tabular data.
#' @param idx Character or numeric vector: Column names or indices to exclude.
#'
#' @return data.frame, tibble, or data.table.
#'
#' @author EDG
#' @export
#' @examples
#' exc(iris, "Species") |> head()
#' exc(iris, c(1, 3)) |> head()
exc <- new_generic("exc", c("x", "idx"), function(x, idx) {
  S7_dispatch()
})

method(inc, class_data.frame) <- function(x, idx) {
  x[, idx, drop = FALSE]
}

method(inc, class_data.table) <- function(x, idx) {
  x[, .SD, .SDcols = idx]
}

method(exc, list(class_data.frame, class_character)) <- function(x, idx) {
  x[, -which(names(x) %in% idx), drop = FALSE]
}

method(exc, list(class_data.frame, class_integer)) <- function(x, idx) {
  x[, -idx, drop = FALSE]
}

method(exc, list(class_data.frame, class_double)) <- function(x, idx) {
  idx <- clean_int(idx)
  x[, -idx, drop = FALSE]
}

method(
  exc,
  list(class_data.table, class_character | class_integer)
) <- function(x, idx) {
  x[, .SD, .SDcols = -idx]
}

method(exc, list(class_data.table, class_double)) <- function(x, idx) {
  idx <- clean_int(idx)
  x[, .SD, .SDcols = -idx]
}


# %% outcome_name ----
#' Get the name of the last column
#'
#' @details
#' This applied to tabular datasets used for supervised learning in rtemis,
#' where, by convention, the last column is the outcome variable and all other columns
#' are features.
#'
#' @param x tabular data.
#'
#' @return Name of the last column.
#'
#' @author EDG
#' @export
#' @examples
#' outcome_name(iris)
outcome_name <- new_generic("outcome_name", "x", function(x) {
  S7_dispatch()
})

method(outcome_name, class_data.frame) <- function(x) {
  names(x)[NCOL(x)]
} # /rtemis::outcome_name


# %% outcome ----
#' Get the outcome as a vector
#'
#' Returns the last column of `x`, which is by convention the outcome variable.
#'
#' @details
#' This applied to tabular datasets used for supervised learning in rtemis,
#' where, by convention, the last column is the outcome variable and all other columns
#' are features.
#'
#' @param x tabular data.
#'
#' @return Vector containing the last column of `x`.
#'
#' @author EDG
#' @export
#' @examples
#' outcome(iris)
outcome <- new_generic("outcome", "x", function(x) {
  S7_dispatch()
}) # /rtemis::outcome

method(outcome, class_data.frame) <- function(x) {
  x[[NCOL(x)]]
}


# %% features ----
#' Get features from tabular data
#'
#' Returns all columns except the last one.
#'
#' @details
#' This can be applied to tabular datasets used for supervised learning in \pkg{rtemis},
#' where, by convention, the last column is the outcome variable and all other columns
#' are features.
#'
#' @param x tabular data: Input data to get features from.
#'
#' @return Object of the same class as the input, after removing the last column.
#'
#' @author EDG
#' @export
#' @examples
#' features(iris) |> head()
features <- new_generic("features", "x", function(x) {
  S7_dispatch()
}) # /rtemis::features

method(features, class_data.frame) <- function(x) {
  if (NCOL(x) < 2) {
    rtemis.core::abort(
      "Input must have at least 2 columns.",
      class = c("rtemis_dim_error", "rtemis_data_error")
    )
  }
  x[, -NCOL(x), drop = FALSE]
}

method(features, class_data.table) <- function(x) {
  if (NCOL(x) < 2) {
    rtemis.core::abort(
      "Input must have at least 2 columns.",
      class = c("rtemis_dim_error", "rtemis_data_error")
    )
  }
  x[, -NCOL(x), with = FALSE]
} # /rtemis::features.class_data.table


# %% numeric_features ----
#' Get numeric features from tabular data
#'
#' Returns the numeric columns among the features (all columns except the last).
#'
#' @details
#' Mirrors [features()]: by \pkg{rtemis} convention the last column is the outcome
#' variable and all other columns are features. This drops the outcome, then keeps
#' the numeric features (both double and integer). Useful, for example, to feed only
#' the continuous features to a decomposition: `decomp(numeric_features(iris), ...)`.
#'
#' @param x tabular data: Input data to get numeric features from.
#'
#' @return Object of the same class as the input, containing only the numeric
#' feature columns.
#'
#' @author EDG
#' @export
#' @examples
#' numeric_features(iris) |> head()
numeric_features <- new_generic("numeric_features", "x", function(x) {
  S7_dispatch()
}) # /rtemis::numeric_features

method(numeric_features, class_data.frame) <- function(x) {
  feat <- features(x)
  feat[, vapply(feat, is.numeric, logical(1L)), drop = FALSE]
}

method(numeric_features, class_data.table) <- function(x) {
  feat <- features(x)
  feat[, vapply(feat, is.numeric, logical(1L)), with = FALSE]
} # /rtemis::numeric_features.class_data.table


# %% feature_names ----
#' Get feature names
#'
#' Returns all column names except the last one
#'
#' @details
#' This applied to tabular datasets used for supervised learning in rtemis,
#' where, by convention, the last column is the outcome variable and all other columns
#' are features.
#'
#' @param x tabular data.
#'
#' @return Character vector of feature names.
#'
#' @author EDG
#' @export
#' @examples
#' feature_names(iris)
feature_names <- new_generic("feature_names", "x", function(x) {
  S7_dispatch()
}) # /rtemis::feature_names

method(feature_names, class_data.frame) <- function(x) {
  if (NCOL(x) < 2) {
    rtemis.core::abort(
      "Input must have at least 2 columns.",
      class = c("rtemis_dim_error", "rtemis_data_error")
    )
  }
  names(x)[-NCOL(x)]
} # /rtemis::feature_names.class_data.frame


# %% check_factor_levels ----
#' Check factor levels
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_factor_levels <- new_generic("check_factor_levels", c("x"))


# %% get_factor_names ----
#' Get factor names (Deprecated)
#'
#' `get_factor_names()` is deprecated. Use [getfactornames()], which returns the
#' names of every factor column of `x`.
#'
#' @param x tabular data.
#'
#' @return Character vector of the names of the factor columns of `x`.
#'
#' @author EDG
#' @export
#' @examples
#' suppressWarnings(get_factor_names(iris))
get_factor_names <- function(x) {
  base::.Deprecated(
    new = "getfactornames",
    package = "rtemis",
    old = "get_factor_names"
  )
  getfactornames(x)
} # /rtemis::get_factor_names


# %% calibrate ----
#' Calibrate Supervised Models
#'
#' @description
#' Fit a calibrator, which corrects the predicted probabilities of a binary
#' classification model or the survival probabilities of a survival model, on
#' cases that the model was not trained on.
#'
#' @param x `Classification`, `Survival`, `ClassificationRes`, or `SurvivalRes`
#' object: Model to calibrate, as `train()` returned it.
#' @param hyperparameters Optional `Hyperparameters` object: Setup using one of
#' the `setup_*` functions. Defines the algorithm of the calibrator.
#' NULL uses [setup_LogisticCalibration] for a classification with fewer than
#' 1,000 calibration cases, [setup_Isotonic] for one with 1,000 or more, and
#' [setup_AFT] for a survival model.
#' @param execution_config Optional `ExecutionConfig` object: Setup using
#' [setup_SerialExecution], [setup_FutureExecution] or [setup_MiraiExecution].
#' The calibrators are trained under it. NULL trains them serially.
#' @param verbosity Integer: Verbosity level.
#' @param calibration Optional tabular data: Calibration cases, predictors and
#' outcome, in the shape `train()` was given. Pass it by name. It is NULL for a
#' resampled model, and for a classification whose cases are given as
#' `predicted_probabilities` and `true_labels`.
#' @param ... Additional arguments passed to specific methods.
#'
#' @section Method-specific parameters:
#'
#' **For `Classification` objects,** in place of `calibration`:
#' * `predicted_probabilities`: Numeric vector: Predicted probability of the
#'   positive class, one per case.
#' * `true_labels`: Factor: Outcome of the same cases in the same order. Its
#'   levels are those of the training outcome.
#'
#' Neither the order of the cases nor the model that predicted them can be
#' checked in these two vectors. `calibration` rules out both mistakes, since
#' `calibrate()` predicts the cases itself.
#'
#' **For `ClassificationRes` and `SurvivalRes` objects:**
#' * `resampler_config`: `ResamplerConfig` object: Resampling of the test cases
#'   of each model, on which its calibrators are trained and assessed.
#' * `train_verbosity`: Integer: Verbosity level of the calibrators' training.
#'
#' @details
#' **Classification.** The calibrator is trained on the predicted probability of
#' the positive class with the observed class, so that a calibrated probability
#' matches the observed frequency. The outcome must have two classes.
#'
#' **Survival.** The calibrator is a survival model trained on the risk score
#' with the observed outcome. Its survival curves, median times, and risk scores
#' are the calibrated prediction. A calibrated curve depends on the risk score
#' alone.
#'
#' **Three sets of cases.** The model is trained on the first set, the
#' calibrator on the second, and both are assessed on the third. The training
#' set of `x` is refused as calibration cases, because a model fits it more
#' closely than new cases. The test set of `x` can calibrate it, but cannot also
#' assess it: the result then has no calibrated test metrics. Both are
#' recognized where the cases are the whole set in its order.
#'
#' **Resampled models.** Each model is calibrated on its own test cases, with a
#' calibrator that is itself resampled. The calibrated metrics of a resample
#' describe all of its test cases, each calibrated by a fit that did not use it.
#'
#' The result records the algorithm (`@calibrator`), and for a single model the
#' number of calibration cases (`@n_calibration`) and the fingerprint of
#' `calibration` (`@calibration_fingerprint`).
#'
#' @section Choosing a calibrator:
#'
#' A calibration map must be monotonic non-decreasing. A map that reorders
#' scores changes the ranking of the predictions, and so changes AUC; a
#' non-decreasing one cannot. [available_calibration] lists the classification
#' algorithms that carry that guarantee. Any other `Hyperparameters` object is
#' accepted and trained like any other model, and the map is then unconstrained.
#'
#' * [setup_Isotonic], the default for a classification with 1,000 or more
#'   calibration cases, fits isotonic regression. The map is a step function,
#'   so it merges nearby scores into ties, which moves AUC slightly in either
#'   direction. It corrects a distortion of any monotonic shape and needs many
#'   cases: with a few hundred, it can make probabilities that were nearly
#'   calibrated less accurate. Fitted probabilities are held at least `1 / (2 * n)` away
#'   from 0 and 1, `n` being the number of calibration cases, so a block of
#'   uniformly labeled cases does not assert certainty.
#' * [setup_LogisticCalibration], the default for a classification with fewer
#'   than 1,000 calibration cases, fits a shift and a slope on the log-odds of
#'   the probability. Two estimated values need fewer cases than isotonic
#'   regression. It corrects probabilities that are too extreme, too moderate,
#'   or wrong in their overall frequency, and no distortion of another shape.
#' * [setup_MonotonicHAL] fits a monotonic Highly Adaptive Lasso on the logit
#'   scale. At its default `smoothness_orders = 1` the map is continuous and
#'   strictly increasing, so it preserves AUC exactly -- but the constraint
#'   that achieves this also makes the map convex on the logit scale, which
#'   costs accuracy whenever the correction needed is concave.
#'   `smoothness_orders = 0` with `penalized = FALSE` lifts that restriction,
#'   at the cost of ties and a markedly slower fit.
#' * [setup_AFT], the default for a survival model, is linear in the risk score,
#'   so it keeps the order of the cases. A tree or a forest of the risk score
#'   does not.
#'
#' The number of calibration cases is that of `calibration` or `true_labels`,
#' and for a resampled model that of its smallest test set, so that one
#' algorithm calibrates all its models. The limit comes from a benchmark on
#' public data sets, `data-raw/benchmark_calibrators.R` in the source
#' repository: logistic calibration had the lower mean Brier score with up to
#' 500 cases, and isotonic regression with 1,000 or more, where the difference
#' was smaller. For a survival model, `data-raw/benchmark_survival_calibrators.R`
#' found mean integrated Brier scores within 0.001 of each other for the
#' distributions "weibull", "lognormal", and "loglogistic" of [setup_AFT] and for
#' a Cox model of the risk score, with 100 to 1,000 cases.
#'
#' @return `CalibratedClassification`, `CalibratedSurvival`,
#' `CalibratedClassificationRes`, or `CalibratedSurvivalRes` object, whose
#' `predict()` returns calibrated predictions.
#'
#' @author EDG
#' @export
#' @examples
#' # --- Classification: training, calibration, and test cases ---
#' set.seed(2026)
#' dat <- data.frame(x1 = rnorm(300), x2 = rnorm(300))
#' dat[["y"]] <- factor(rbinom(300, 1L, plogis(dat[["x1"]] - dat[["x2"]])))
#' mod <- train(
#'   dat[1:150, ],
#'   dat_test = dat[226:300, ],
#'   hyperparameters = setup_GLM()
#' )
#' mod_cal <- calibrate(mod, calibration = dat[151:225, ])
#' mod_cal
#'
#' # --- Classification, resampled: no calibration data ---
#' resmod <- train(
#'   dat,
#'   hyperparameters = setup_GLM(),
#'   outer_resampling_config = setup_KFold(n_resamples = 3L)
#' )
#' calibrate(resmod)
#'
#' # --- Survival ---
#' lung <- set_survival_outcome(
#'   na.omit(survival::lung[, c("time", "status", "age", "sex", "ph.ecog")]) |>
#'     transform(status = status == 2),
#'   time = "time",
#'   event = "status",
#'   time_unit = "days"
#' )
#' surv <- train(lung[1:120, ], hyperparameters = setup_AFT())
#' surv_cal <- calibrate(surv, calibration = lung[121:226, ])
#' predict(surv_cal, features(lung[1:3, ]), times = c(180, 365))
calibrate <- new_generic(
  "calibrate",
  ("x"),
  function(
    x,
    hyperparameters = NULL,
    execution_config = NULL,
    verbosity = 1L,
    calibration = NULL,
    ...
  ) {
    force_supplied()
    S7_dispatch()
  }
) # /rtemis::calibrate


# %% freeze ----
#' Freeze Hyperparameters
#'
#' @param x `Hyperparameters` object.
#'
#' @author EDG
#' @keywords internal
#' @noRd
freeze <- new_generic("freeze", "x")


# %% lock ----
#' Lock Hyperparameters
#'
#' @param x `Hyperparameters` object.
#'
#' @author EDG
#' @keywords internal
#' @noRd
lock <- new_generic("lock", "x")


# %% needs_tuning ----
#' needs_tuning
#'
#' @keywords internal
#' @noRd
needs_tuning <- new_generic("needs_tuning", "x")


# %% training_device ----
#' The compute device an algorithm will train on, or NULL
#'
#' Answered before training starts, so `train()` can name it in its resources
#' line, and again by the algorithm when it fits. Free of side effects beyond
#' an error for a device the machine lacks.
#'
#' `requested` is the execution config's `DeviceConfig`, or NULL for automatic
#' selection. A method returns the device type it will use: the requested one if
#' the algorithm can use it, the CPU if it cannot, or its automatic choice.
#' NULL means the CPU by definition -- every algorithm without a method.
#'
#' @keywords internal
#' @noRd
training_device <- new_generic(
  "training_device",
  "x",
  function(x, requested = NULL) {
    force_supplied()
    S7_dispatch()
  }
)


# %% get_factor_levels ----
#' @name get_factor_levels
#'
#' @title
#' Get factor levels from data.frame or similar
#'
#' @usage
#' get_factor_levels(x)
#'
#' @param x tabular data.
#'
#' @return Named list of factor levels. Names correspond to column names.
#'
#' @author EDG
#' @keywords internal
#' @noRd
get_factor_levels <- new_generic(
  "get_factor_levels",
  "x",
  function(x) S7_dispatch()
)

method(get_factor_levels, class_data.frame) <- function(x) {
  factor_index <- which(sapply(x, is.factor))
  lapply(x[, factor_index, drop = FALSE], levels)
}

method(get_factor_levels, class_data.table) <- function(x) {
  factor_index <- which(sapply(x, is.factor))
  # with = FALSE slightly more performance than using .SD
  lapply(x[, factor_index, with = FALSE], levels)
}


# %% is_tuned ----
is_tuned <- new_generic("is_tuned", "x")


# %% get_tuned_status ----
get_tuned_status <- new_generic("get_tuned_status", "x")


# %% one_hot ----
one_hot <- new_generic("one_hot", "x")


# --- Custom S7 validators -------------------------------------------------------------------------
# %% preprocessed ----
#' Get preprocessed data from `Preprocessor`.
#'
#' Returns the preprocessed data from a `Preprocessor` object.
#'
#' @details
#' A data.table is returned as a copy made with [data.table::copy()], so
#' modifying the result by reference, with `:=` or `set()`, leaves `x`
#' unchanged.
#'
#' @param x `Preprocessor`: A `Preprocessor` object.
#'
#' @return The preprocessed data, as a data.frame, data.table, or tibble,
#' matching the data passed to [preprocess()]. When validation or test data were
#' also preprocessed, a named list with elements `training`, `validation`, and
#' `test`, as supplied.
#'
#' @author EDG
#' @export
#' @examples
#' prp <- preprocess(iris, setup_Preprocessor(scale = TRUE, center = TRUE))
#' preprocessed(prp)
preprocessed <- new_generic("preprocessed", "x", function(x) {
  S7_dispatch()
}) # /rtemis::preprocessed


# %% transformed ----
#' Get transformed data from `Decomposition`
#'
#' Returns the components a `Decomposition` computed for the data it was fitted
#' on.
#'
#' @details
#' Each call returns a new data.table, so modifying the result by reference,
#' with `:=` or `set()`, leaves `x` unchanged. The columns are the components
#' only, named as in the output of [apply_decomposition()], which computes the
#' components of new data.
#'
#' @param x `Decomposition`: A `Decomposition` object.
#'
#' @return data.table: One row per case, one column per component.
#'
#' @author EDG
#' @export
#' @examples
#' iris_pca <- decomp(exc(iris, "Species"), config = setup_PCA(), verbosity = 0L)
#' transformed(iris_pca)
transformed <- new_generic("transformed", "x", function(x) {
  S7_dispatch()
}) # /rtemis::transformed


# %% clusters ----
#' Get cluster assignments from `Clustering`
#'
#' Returns the cluster each case of the data a `Clustering` was fitted on is
#' assigned to.
#'
#' @details
#' Cluster labels are integers from 1 to the number of clusters fitted. An
#' algorithm with a noise label, such as DBSCAN, labels noise cases 0. A soft
#' clustering assigns each case to the cluster of its highest membership;
#' [get_membership()] returns the membership matrix.
#'
#' @param x `Clustering`: A `Clustering` object.
#'
#' @return Integer vector: One cluster label per case.
#'
#' @author EDG
#' @export
#' @examplesIf requireNamespace("flexclust", quietly = TRUE)
#' iris_km <- cluster(exc(iris, "Species"), config = setup_KMeans(), verbosity = 0L)
#' clusters(iris_km)
clusters <- new_generic("clusters", "x", function(x) {
  S7_dispatch()
}) # /rtemis::clusters


# %% get_membership ----
#' Get cluster membership from a soft `Clustering`
#'
#' Returns, for each case of the data a soft clustering was fitted on, its
#' weight on each cluster: a fuzzy membership degree for c-means, a posterior
#' probability for a Gaussian mixture model.
#'
#' @details
#' Column `j` is named `"j"` and corresponds to cluster label `j` in the output
#' of [clusters()]. Each row sums to 1. Each call returns a new data.table, so
#' modifying the result by reference leaves `x` unchanged. A hard clustering, which assigns
#' each case to one cluster with no weights, raises an error.
#'
#' @param x `Clustering`: A soft `Clustering` object, produced by an algorithm
#' such as CMeans or GMM.
#'
#' @return data.table: One row per case, one column per cluster.
#'
#' @author EDG
#' @export
#' @examplesIf requireNamespace("e1071", quietly = TRUE)
#' iris_cm <- cluster(exc(iris, "Species"), config = setup_CMeans(), verbosity = 0L)
#' get_membership(iris_cm)
get_membership <- new_generic("get_membership", "x", function(x) {
  S7_dispatch()
}) # /rtemis::get_membership


# --- Internal functions ---------------------------------------------------------------------------

# %% serializable_props ----
#' Properties of an S7 object to serialize
#'
#' Reports keep every published property, including observed state. Other
#' objects keep every property `prop_serialized()` admits, so a flat config
#' drops the same fields a config family does. Config-family classes (`Hyperparameters`,
#' `DecompositionConfig`, `ClusteringConfig`) override this to return their
#' canonical public shape (`algorithm` + the computed parameter list + any base
#' fields), so the per-algorithm properties they declare -- redundant with the
#' computed list -- are not duplicated into the serialized output. See methods
#' in the respective class files.
#'
#' @param x S7 object.
#'
#' @return Named list of properties to serialize.
#'
#' @author EDG
#' @keywords internal
#' @noRd
serializable_props <- new_generic("serializable_props", "x")

method(serializable_props, S7_object) <- function(x) {
  values <- props(x)
  declared <- S7_class(x)@properties
  artifact <- class_metadata(S7_class(x), "artifact_schema")
  publication <- schema_publication(S7_class(x))
  observed <- !is.null(publication) && publication@kind == "report"
  keep <- vapply(
    names(values),
    function(nm) {
      # Reconstructed classes serialize the document they were read from,
      # including report state and family discriminators.
      if (!is.null(artifact)) {
        return(nm %in% names(artifact[["properties"]]))
      }
      # A property this object holds but does not declare cannot be judged, so
      # it is kept.
      is.null(declared[[nm]]) ||
        if (observed) {
          prop_published(declared[[nm]])
        } else {
          prop_serialized(declared[[nm]])
        }
    },
    logical(1L)
  )
  values <- values[artifact_present_names(x, names(values)[keep])]
  for (nm in names(values)) {
    if (!is.null(declared[[nm]])) {
      values[nm] <- list(wire_value(values[[nm]], declared[[nm]]))
    }
  }
  values
} # /rtemis::serializable_props.S7_object


# %% S7_to_list ----
S7_to_list <- function(x) {
  if (S7_inherits(x)) {
    x <- serializable_props(x)
  }
  if (is.list(x) && !is.data.frame(x)) {
    x <- lapply(x, S7_to_list)
  }
  x
} # /rtemis::S7_to_list


# %% repr, S7 ----
# generic for S7 objects, when no more specific method is defined.
method(repr, S7_object) <- function(x, limit = -1L, output_type = NULL, ...) {
  paste0(
    repr_S7name(x, output_type = output_type),
    "\n",
    repr_ls(props(x), limit = limit, output_type = output_type, ...)
  )
} # /rtemis::repr.S7_object


method(print, S7_object) <- function(x, ...) {
  cat(repr(x, ...), "\n")
  invisible(x)
} # /rtemis::print.S7_object

# rtemis-package.R
# ::rtemis::
# 2015- EDG rtemis.org

#' \pkg{rtemis}: Advanced Machine Learning and Visualization
#'
#' @description
#' Schema-driven machine learning for validated, observable, auditable, and reproducible
#' machine learning workflows.
#'
#' @section Online Documentation and Vignettes:
#' <https://docs.rtemis.org/r/ml>
#'
#' @section Visualization:
#' Model plots (`plot_true_pred()`, `plot_roc()`, `plot_pr()`, `plot_varimp()`,
#' `plot_metric()`, `plot_learning()`, `plot_session()`, `plot_manhattan()`) and `present()` render
#' interactive charts through 'rtemis.draw', which also provides the `draw_*()` functions for
#' data. `draw_linad()` draws a LINAD tree.
#'
#' @section Supervised Learning:
#' By convention, the last column of the data is the outcome variable, and all other columns are
#' predictors. Convenience function [set_outcome] can be used to move a specified column to the
#' end of the data.
#' Regression, classification, and survival models are trained with `train()`, which preprocesses,
#' trains, tunes, and tests models on multiple resamples. A survival outcome combines a time and an
#' event column: see [set_survival_outcome].
#' Use [available_supervised] to get a list of available algorithms
#'
#' @section Classification:
#' For training of binary classification models, the outcome should be provided as a factor,
#' with the *second* level of the factor being the 'positive' class.
#'
#' @section Clustering:
#' Clustering is performed using `cluster()`.
#' Use [available_clustering] to get a list of available algorithms.
#'
#' @section Decomposition:
#' Decomposition is performed using `decomp()`.
#' Use [available_decomposition] to get a list of available algorithms.
#'
#' @section Type Documentation:
#' Function documentation includes input type (e.g. "Character", "Integer",
#' "Float"/"Numeric", etc).
#' When applicable, value ranges are provided in interval notation. For example, Float: [0, 1)
#' means floats between 0 and 1 including 0, but excluding 1.
#' Categorical variables may include set of allowed values using curly braces.
#' For example, Character: \{"future", "mirai", "none"\}.
#'
#' @section Tabular Data:
#' \pkg{rtemis} internally uses methods for efficient handling of tabular data, with support for
#' `data.frame`, `data.table`, and `tibble`. If a function is documented as accepting
#' "tabular data", it accepts any of these data structures. A function documented as accepting
#' only one of these accepts only that structure.
#' For example, some optimized `data.table` operations that perform in-place modifications only
#' work with `data.table` objects.
#'
#' @section Error Conditions:
#' Errors are signalled as classed conditions that can be handled with
#' [tryCatch()]. See [rtemis_conditions] for the class hierarchy.
#'
#' @name rtemis-package
#' @import stats methods graphics data.table rtemis.core
#' @rawNamespace import(S7, except = ":=")
# data.table's `:=` is the operator rtemis uses inside `[.data.table`; S7's
# `:=`, exported by S7 releases after 0.2.2, is excluded so the two imports do
# not collide.
# rtemis.core exports `gray()` (colored text); grDevices::gray() is excluded so
# it does not mask it. `grDevices::gray()` is called explicitly where the
# grayscale palette is needed.
#' @importFrom utils tail
#' @rawNamespace import(grDevices, except = gray)
"_PACKAGE"

NULL

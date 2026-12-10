# test_SetupIntegers.R
# ::rtemis::
# 2026- EDG rtemis.org

# Every setup function reads a whole-number double as an integer for each
# integer-typed argument, through apply_setup_defaults(), and rejects a
# fractional double. Each case uses the argument's integer default.

setup_integer_cases <- function() {
  ns <- asNamespace("rtemis")
  setups <- grep("^setup_", getNamespaceExports(ns), value = TRUE)
  cases <- list()
  for (name in setups) {
    fn <- get(name, envir = ns)
    calls <- Filter(
      function(e) {
        is.call(e) && identical(e[[1L]], as.name("apply_setup_defaults"))
      },
      as.list(body(fn))
    )
    if (length(calls) == 0L) {
      next
    }
    cls <- eval(calls[[1L]][[2L]], ns)
    for (arg in intersect(names(formals(fn)), names(cls@properties))) {
      fields <- rtemis:::get_spec_fields(cls@properties[[arg]])
      if (!identical(fields[["type"]], "integer")) {
        next
      }
      # A default that reads another argument evaluates only inside a call.
      default <- tryCatch(
        eval(formals(fn)[[arg]], ns),
        error = function(e) NULL
      )
      if (!is.integer(default) || length(default) != 1L) {
        next
      }
      cases[[length(cases) + 1L]] <- list(
        name = name,
        fn = fn,
        arg = arg,
        value = default
      )
    }
  }
  cases
}

test_that("setup functions read whole-number doubles as integers", {
  cases <- setup_integer_cases()
  expect_gt(length(cases), 150L)
  for (case in cases) {
    args <- stats::setNames(list(as.double(case[["value"]])), case[["arg"]])
    config <- do.call(case[["fn"]], args)
    expect_identical(
      S7::prop(config, case[["arg"]]),
      case[["value"]],
      label = paste0(case[["name"]], "(", case[["arg"]], ")")
    )
  }
})

test_that("setup functions reject fractional doubles for integer arguments", {
  for (case in setup_integer_cases()) {
    args <- stats::setNames(list(case[["value"]] + 0.5), case[["arg"]])
    expect_error(
      do.call(case[["fn"]], args),
      class = "rtemis_input_error",
      label = paste0(case[["name"]], "(", case[["arg"]], " = ", args[[1L]], ")")
    )
  }
})

test_that("an integer search domain of doubles reads as integers", {
  h <- setup_LightGBM(num_leaves = tune_over(8, 16))
  expect_identical(tuning_grid(h)[["num_leaves"]], c(8L, 16L))
})

test_that("an integer argument that holds a list is read element by element", {
  expect_identical(
    setup_Custom(resamples = list(1:3, 4:6))@resamples,
    list(1:3, 4:6)
  )
  expect_identical(
    setup_Custom(resamples = list(c(1, 2, 3), c(4, 5, 6)))@resamples,
    list(1:3, 4:6)
  )
  expect_error(
    setup_Custom(resamples = list(1:3, c(4, 5.5))),
    "resamples[[2]]",
    fixed = TRUE,
    class = "rtemis_input_error"
  )
})

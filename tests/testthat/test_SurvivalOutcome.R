# test_SurvivalOutcome.R
# ::rtemis::
# 2026- EDG rtemis.org

# %% survival_outcome() ----
test_that("survival_outcome() holds times, events, and the unit", {
  y <- survival_outcome(c(5, 8, 12), c(TRUE, FALSE, TRUE), "months")
  expect_length(y, 3L)
  expect_identical(survival_time(y), c(5, 8, 12))
  expect_identical(survival_event(y), c(1, 0, 1))
  expect_identical(rtemis:::survival_time_unit(y), "months")
  expect_identical(y, survival_outcome(c(5, 8, 12), c(1L, 0L, 1L), "months"))
  expect_identical(as.character(y), c("5", "8+", "12"))
})

test_that("survival_outcome() refuses every ambiguous event coding", {
  for (event in list(c(1, 2, 1), c(0, 1, 2), factor(c("a", "b", "a")), "1")) {
    expect_error(
      survival_outcome(c(5, 8, 12)[seq_along(event)], event),
      class = "rtemis_input_error"
    )
  }
  expect_error(
    survival_outcome(c(5, 8, 12), c(1, 2, 1)),
    "event = status == 2",
    fixed = TRUE
  )
})

test_that("survival_outcome() refuses times that no survival model accepts", {
  for (time in list(c(0, 1), c(-1, 1), c(Inf, 1), c("1", "2"))) {
    expect_error(
      survival_outcome(time, c(1, 0)),
      class = "rtemis_input_error"
    )
  }
  expect_error(survival_outcome(1:3, c(1, 0)), class = "rtemis_length_error")
  expect_error(survival_outcome(1, 1, "fortnights"), "must be one of")
})

test_that("a missing time or event makes the whole case missing", {
  y <- survival_outcome(c(5, NA, 7), c(1, 1, NA))
  expect_identical(is.na(y), c(FALSE, TRUE, TRUE))
  expect_identical(survival_time(y), c(5, NA, NA))
  expect_identical(survival_event(y), c(1, NA, NA))
})

# %% Vector methods ----
test_that("row operations keep time, event, unit, and class together", {
  y <- survival_outcome(c(5, 8, 12, 5), c(1, 0, 1, 1), "days")
  expect_identical(y[c(3, 1)], survival_outcome(c(12, 5), c(1, 1), "days"))
  expect_identical(y[[2L]], survival_outcome(8, 0, "days"))
  expect_identical(c(y[1:2], y[3:4]), y)
  expect_identical(rep(y[1L], 2L), survival_outcome(c(5, 5), c(1, 1), "days"))
  expect_identical(unique(y), y[1:3])
  y[2L] <- survival_outcome(9, 1, "days")
  expect_identical(y[[2L]], survival_outcome(9, 1, "days"))
  expect_error(y[1L] <- 3, class = "rtemis_type_error")
  expect_error(c(y, 1), class = "rtemis_type_error")
  expect_error(
    c(y, survival_outcome(1, 1, "years")),
    "same time unit"
  )
})

test_that("arithmetic and numeric summaries of a survival outcome abort", {
  y <- survival_outcome(c(5, 8, 12), c(1, 0, 1))
  expect_identical(y == y, rep(TRUE, 3L))
  operations <- list(
    function() y - y,
    function() y + 1,
    function() y > 5,
    function() abs(y),
    function() sum(y),
    function() range(y),
    function() mean(y),
    function() stats::median(y),
    function() as.numeric(y),
    function() as.integer(y),
    function() sort(y)
  )
  for (operation in operations) {
    expect_error(
      operation(),
      class = "rtemis_unsupported_error",
      info = deparse(body(operation))
    )
  }
})

test_that("the column survives the operations of every table class", {
  dat <- data.frame(
    a = 1:6,
    days = c(3, 5, 2, 8, 9, 4),
    died = c(1, 0, 1, 1, 0, 1)
  )
  makers <- list(as.data.frame, data.table::as.data.table)
  if (requireNamespace("tibble", quietly = TRUE)) {
    makers <- c(makers, tibble::as_tibble)
  }
  for (make in makers) {
    x <- set_survival_outcome(make(dat), "days", "died", "days")
    expect_identical(class(x), class(make(dat)))
    expect_identical(names(x), c("a", "survival"))
    expect_identical(rtemis:::supervised_type(x), "Survival")
    half <- rbind(x[1:3, ], x[4:6, ])
    expect_identical(outcome(half), outcome(x))
    expect_identical(
      survival_time(outcome(x[c(6, 2), ])),
      c(4, 5)
    )
    expect_identical(survival_event(outcome(x[c(6, 2), ])), c(1, 0))
  }
})

# %% set_survival_outcome() ----
test_that("set_survival_outcome() removes both sources and leaves the input alone", {
  dat <- data.table::data.table(days = c(3, 5), a = 1:2, died = c(TRUE, FALSE))
  x <- set_survival_outcome(dat, "days", "died")
  expect_identical(names(x), c("a", "survival"))
  expect_identical(names(dat), c("days", "a", "died"))
  expect_null(rtemis:::survival_time_unit(outcome(x)))
  expect_error(set_survival_outcome(dat, "day", "died"), "not found")
  expect_error(set_survival_outcome(dat, "days", "days"), "two columns")
  names(dat)[[2L]] <- "survival"
  expect_error(set_survival_outcome(dat, "days", "died"), "named \"survival\"")
})

# %% check_supervised() ----
test_that("check_supervised() refuses outcomes that cannot be trained on", {
  dat <- data.frame(a = 1:4, days = c(3, 5, 2, 8), died = c(1, 0, 1, 1))
  x <- set_survival_outcome(dat, "days", "died", "days")
  check <- function(...) rtemis:::check_supervised(..., verbosity = 0L)
  expect_no_error(check(x, dat_test = x))

  leaked <- list(
    time = cbind(t2 = dat[["days"]], x),
    event = cbind(e2 = dat[["died"]], x),
    event_factor = cbind(e3 = factor(dat[["died"]]), x)
  )
  for (nm in names(leaked)) {
    expect_error(check(leaked[[nm]]), "must not repeat", info = nm)
  }

  censored <- set_survival_outcome(
    transform(dat, died = 0),
    "days",
    "died",
    "days"
  )
  expect_error(check(censored), "at least one event")
  expect_error(
    check(x, dat_test = set_survival_outcome(dat, "days", "died", "weeks")),
    "same time unit"
  )

  surv <- data.frame(a = 1:4)
  surv[["y"]] <- survival::Surv(dat[["days"]], dat[["died"]])
  expect_error(check(surv), "set_survival_outcome", fixed = TRUE)
})

# %% Stratification ----
test_that("every fold of a rare-event outcome has an event", {
  set.seed(2026)
  n <- 200L
  event <- rep(0, n)
  event[sample.int(n, 12L)] <- 1
  y <- survival_outcome(rexp(n), event)
  folds <- resample(y, setup_KFold(10L, seed = 1L), verbosity = 0L)@resamples
  held_out <- vapply(
    folds,
    function(i) sum(survival_event(y[-i])),
    numeric(1L)
  )
  expect_true(all(held_out >= 1))
  expect_identical(sum(held_out), 12)
  expect_identical(
    sort(unlist(lapply(folds, function(i) seq_len(n)[-i]), use.names = FALSE)),
    seq_len(n)
  )
})

test_that("strata separate events from censorings, then early from late times", {
  y <- survival_outcome(c(1:20, 1:20), rep(c(1, 0), each = 20L))
  strata <- rtemis:::strat_groups(y, 4L, min_size = 5L)
  expect_identical(strata[["n_groups"]], 8L)
  expect_identical(strata[["n_bins"]], 4L)
  expect_identical(as.integer(table(strata[["groups"]])), rep(5L, 8L))
  expect_length(
    intersect(strata[["groups"]][1:20], strata[["groups"]][21:40]),
    0L
  )
  # Fewer cases than four strata of ten.
  expect_identical(
    rtemis:::strat_groups(y, 4L, min_size = 10L)[["n_groups"]],
    4L
  )
})

test_that("a right-censored Surv object stratifies as a survival outcome", {
  time <- c(1:20, 1:20)
  event <- rep(c(1, 0), each = 20L)
  config <- setup_KFold(5L, seed = 3L)
  expect_identical(
    resample(survival::Surv(time, event), config, verbosity = 0L)@resamples,
    resample(survival_outcome(time, event), config, verbosity = 0L)@resamples
  )
})

# %% data_fingerprint() ----
test_that("the fingerprint of a data set sees both times and events", {
  dat <- data.frame(a = 1:3, days = c(3, 5, 2), died = c(1, 0, 1))
  x <- set_survival_outcome(dat, "days", "died")
  flipped <- set_survival_outcome(
    transform(dat, died = 1 - died),
    "days",
    "died"
  )
  methods <- "object"
  if (requireNamespace("arrow", quietly = TRUE)) {
    methods <- c(methods, "table")
  }
  for (method in methods) {
    expect_true(is_same_data(
      data_fingerprint(x, method = method),
      data_fingerprint(x, method = method)
    ))
    expect_false(is_same_data(
      data_fingerprint(x, method = method),
      data_fingerprint(flipped, method = method)
    ))
  }
})

test_that("no function reads a survival outcome as complex numbers", {
  s <- survival_outcome(c(5, 8, 12), c(1, 0, 1), "months")
  for (f in list(Re, Im, Mod, Arg, Conj)) {
    expect_error(f(s), "does not apply to a survival outcome")
  }
  for (value in list(99, complex(real = -4, imaginary = 7))) {
    expect_error(s[[2L]] <- value, "must be a survival outcome")
  }
  expect_error(s[[2L]] <- survival_outcome(1, 1, "days"), "same time unit")
  expect_error(s[[2L]] <- s[1:2], "length 1")
  s[[2L]] <- s[[1L]]
  expect_identical(survival_time(s), c(5, 5, 12))
  length(s) <- 2L
  expect_true(rtemis:::is_survival_outcome(s))
  expect_length(s, 2L)
})

test_that("the two parts of an outcome are read back, from both of its forms", {
  time <- c(5, 8, NA, 12)
  event <- c(1, 0, 1, 1)
  s <- survival_outcome(time, event, "months")
  expect_identical(survival_time(s), time)
  # A case with a missing part is missing.
  expect_identical(survival_event(s), c(1, 0, NA, 1))
  expect_identical(
    survival_outcome(survival_time(s), survival_event(s), "months"),
    s
  )
  stored <- rtemis:::as_SurvivalOutcome(s[-3L])
  expect_identical(survival_time(stored), c(5, 8, 12))
  expect_identical(survival_event(stored), c(1, 0, 1))
  for (x in list(1:3, data.frame(a = 1), NULL, survival::Surv(1:2, 1:0))) {
    expect_error(
      survival_time(x),
      "must be a survival outcome",
      class = "rtemis_type_error"
    )
    expect_error(survival_event(x), "must be a survival outcome")
  }
})

test_that("a config names two distinct columns, or no outcome", {
  expect_error(
    setup_SurvivalOutcome("a", "a"),
    "time and event must name two different columns"
  )
  expect_error(
    .list_to_SuperConfig(list(outcome = list())),
    "must name its `time` and `event`"
  )
  expect_null(.list_to_SuperConfig(list(outcome = NULL))@outcome)
})

# test_Session_sink.R
# ::rtemis::
# 2026- EDG rtemis.org

# Tests for the envelope that a session's nodes send to the rtemis.core message sink.

sink_events <- function(expr) {
  seen <- list()
  rtemis.core::with_msg_sink(
    function(m) seen[[length(seen) + 1L]] <<- m,
    {
      session_start(verbosity = 0L)
      on.exit(session_clear(), add = TRUE)
      force(expr)
    }
  )
  seen
}

field <- function(events, name) {
  vapply(events, function(m) m[[name]] %||% NA_character_, character(1L))
}

test_that("a node sends a start and an end, with its status at each", {
  events <- sink_events({
    id <- node_enter("train_alg", label = "CART")
    node_exit(id)
  })
  expect_identical(field(events, "phase"), c("start", "end"))
  expect_identical(field(events, "status"), c("running", "completed"))
  expect_identical(field(events, "level"), c("info", "info"))
  expect_identical(field(events, "kind"), c("train_alg", "train_alg"))
})

test_that("a failed node ends at the level of an error", {
  events <- sink_events({
    id <- node_enter("train_alg", label = "CART")
    node_exit(id, status = "failed")
  })
  expect_identical(field(events, "status"), c("running", "failed"))
  expect_identical(field(events, "level"), c("info", "error"))
})

test_that("an added node sends one end event with its status", {
  events <- sink_events(session_add_node("outer_fold", status = "aborted"))
  expect_identical(field(events, "phase"), "end")
  expect_identical(field(events, "status"), "aborted")
})

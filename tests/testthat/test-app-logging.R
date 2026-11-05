test_that("app_log() writes `LEVEL [scope] [session] message`", {
  setup_logging("DEBUG")
  withr::defer(setup_logging("INFO"))
  loc <- "Halifax {not glue}"
  out <- capture.output(
    app_log("INFO", "map", "Moved view to '{loc}'", session = NULL),
    type = "message"
  )
  expect_identical(out, "INFO [map] Moved view to 'Halifax {not glue}'")

  session <- list(token = "3f9a1c2e5b7d")
  out <- capture.output(
    app_log("WARN", "report", "Something", session = session),
    type = "message"
  )
  expect_identical(out, "WARN [report] [3f9a1c2e] Something")
})

test_that("app_log() keeps messages on one line", {
  setup_logging("INFO")
  err <- "! Error running quarto.\nCaused by error:\n\033[31mx\033[39m failed"
  out <- capture.output(
    app_log("ERROR", "report", "Failed: {err}", session = NULL),
    type = "message"
  )
  expect_identical(
    out,
    "ERROR [report] Failed: ! Error running quarto. Caused by error: x failed"
  )
})

test_that("app_log() respects the level threshold", {
  setup_logging("INFO")
  out <- capture.output(
    app_log("DEBUG", "map", "Hidden", session = NULL),
    type = "message"
  )
  expect_length(out, 0)
})

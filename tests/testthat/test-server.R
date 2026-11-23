test_that("the registry lists one dataset per variable", {
  expect_setequal(
    tdi_datasets()$variable,
    c("chl", "mld", "sic", "sss", "sst", "wsp")
  )
  # one viridisLite palette per variable
  palettes <- tdi_datasets()$palette
  expect_false(anyDuplicated(palettes) > 0)
  for (option in palettes) {
    expect_length(viridisLite::viridis(2, option = option), 2)
  }
  expect_error(dfo_spec("par"), "Unknown variable")
  expect_error(dfo_spec("par"), "chl")
  expect_error(tdi_fetch("par", "2026-04-22"), "Available variables")
})

test_that("the server URL can be overridden", {
  old_url <- getOption("TDIML.url")
  on.exit(options(TDIML.url = old_url))
  options(TDIML.url = "https://example.org/erddap/")
  expect_equal(tdi_server(), "https://example.org/erddap/")
})

test_that("check_time() normalises and rejects dates", {
  range <- as.Date(c("2000-01-01", "2020-01-01"))
  expect_equal(check_time("2010-01-01", range), as.Date(rep("2010-01-01", 2)))
  expect_equal(
    check_time(c("2011-01-01", "2010-01-01"), range),
    as.Date(c("2010-01-01", "2011-01-01"))
  )
  expect_error(check_time("not a date", range), "one date or two")
  expect_error(check_time(as.Date(rep("2010-01-01", 3)), range), "two dates")
  expect_error(check_time("2021-01-01", range), "must be between")
})

test_that("check_bounds() normalises and rejects bounds", {
  expect_equal(check_bounds(NULL, c(45, 52), "latitude"), c(45, 52))
  expect_equal(check_bounds(c(49, 48), c(45, 52), "latitude"), c(48, 49))
  expect_equal(check_bounds(48, c(45, 52), "latitude"), c(48, 48))
  expect_error(check_bounds("a", c(45, 52), "latitude"), "one or two numbers")
  expect_error(
    check_bounds(c(44, 48), c(45, 52), "latitude"),
    "must be between"
  )
})

test_that("count_cells() counts a full map and applies stride to every axis", {
  time <- as.Date(c("2020-01-01", "2020-01-01"))
  latitude <- c(45.203125, 51.901042)
  longitude <- c(-71.296875, -55.401042)
  expect_equal(count_cells(time, latitude, longitude, 1), 644 * 1527)
  days <- as.Date(c("2020-01-01", "2020-01-04"))
  expect_equal(
    count_cells(days, latitude, longitude, 2),
    2 * ceiling(644 / 2) * ceiling(1527 / 2)
  )
})

test_that("check_size() stops oversized requests", {
  expect_silent(check_size(10, 10))
  expect_error(check_size(11, 10), "max_cells")
})

test_that("keep_requested() does not pass off a neighbouring date", {
  data <- data.frame(time = as.Date(c("2026-04-02", "2026-04-04")))
  gap <- as.Date(c("2026-04-03", "2026-04-03"))
  expect_error(
    keep_requested(data[2, , drop = FALSE], gap),
    "closest available date"
  )
  expect_warning(
    out <- keep_requested(data, as.Date(c("2026-04-02", "2026-04-03"))),
    "2026-04-04"
  )
  expect_equal(out$time, as.Date("2026-04-02"))
})

test_that("tidy_griddap() returns plain columns and dates", {
  raw <- data.frame(longitude = -62, latitude = 48, sst = 1)
  raw$time <- "2026-04-22T00:00:00Z"
  out <- tidy_griddap(raw, "sst")
  expect_named(out, c("time", "latitude", "longitude", "sst"))
  expect_s3_class(out$time, "Date")
})

test_that("dfo_info() reuses metadata until it is too old", {
  calls <- 0
  local_mocked_bindings(
    info = function(...) {
      calls <<- calls + 1
      calls
    },
    .package = "rerddap"
  )
  withr::local_options(TDIML.url = "https://example.org/erddap/")
  rm(list = ls(info_cache), envir = info_cache)
  withr::defer(rm(list = ls(info_cache), envir = info_cache))

  expect_equal(dfo_info("sst"), 1)
  expect_equal(dfo_info("sst"), 1)
  expect_equal(dfo_info("chl"), 2)

  withr::local_options(TDIML.info_max_age = 0)
  expect_equal(dfo_info("sst"), 3)
})

test_that("tdi_ping() reports an unreachable server", {
  withr::local_options(TDIML.url = "http://127.0.0.1:9/erddap/")
  expect_message(up <- tdi_ping(timeout = 2), "not responding")
  expect_false(up)
})

test_that("request_area() orders the bounds and needs all four", {
  expect_identical(
    request_area(-60, -65, 50, 46),
    list(lng1 = -65, lat1 = 46, lng2 = -60, lat2 = 50)
  )
  expect_null(request_area(NA, -65, 50, 46))
})

test_that("check_request() catches what the user can fix", {
  ok <- list(
    variable = "sst",
    time = as.Date("2026-04-22"),
    longitude = c(-65, -60),
    latitude = c(46, 50),
    stride = 1
  )
  expect_null(check_request(ok))
  for (bad in list(0, 1.5, NA, NULL)) {
    expect_match(check_request(modifyList(ok, list(stride = bad))), "stride")
  }
  expect_match(
    check_request(modifyList(ok, list(latitude = c(46, NA)))),
    "coordinates"
  )
  expect_match(
    check_request(modifyList(
      ok,
      list(time = as.Date(c("2026-04-22", "2026-04-01")))
    )),
    "before"
  )
})

test_that("check_request() limits date ranges to a week", {
  args <- list(
    variable = "sst",
    time = as.Date(c("2026-04-01", "2026-04-07")),
    longitude = c(-65, -60),
    latitude = c(46, 50),
    stride = 1
  )
  expect_null(check_request(args))
  args$time[2] <- as.Date("2026-04-08")
  expect_match(check_request(args), "8 days.*7 days at most")
})

test_that("condition_text() gives cli messages as plain text", {
  e <- tryCatch(
    cli::cli_abort(c("Unknown variable: {.val x}.", "i" = "Try {.val sst}.")),
    error = identity
  )
  expect_identical(condition_text(e), "Unknown variable: \"x\". Try \"sst\".")
})

test_that("check_local_ranges() applies the limits of the file server", {
  days <- as.Date(c("2026-04-01", "2026-04-05"))
  months <- as.Date(c("2026-01-01", "2026-04-01"))
  expect_null(check_local_ranges(days, months))
  expect_match(
    check_local_ranges(as.Date(c("2026-01-01", "2026-03-01")), months),
    "31 days at most"
  )
  expect_match(
    check_local_ranges(days, as.Date(c("2025-01-01", "2026-04-01"))),
    "12 months at most"
  )
  expect_match(check_local_ranges(rev(days), months), "must come before")
})

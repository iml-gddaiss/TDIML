inputs <- list(
  variable = "sst",
  time_resolution = "daily",
  period = "date",
  date = as.Date("2026-04-22"),
  range = as.Date(c("2026-04-01", "2026-04-07")),
  monthly_period = "month",
  year = "2025",
  month = "3",
  start_year = "2024",
  start_month = "11",
  end_year = "2025",
  end_month = "2",
  monthly_statistic = "count",
  clim_period = "months",
  clim_month = "11",
  clim_statistic = "sd"
)

test_that("files_request() reads the inputs of each time resolution", {
  daily <- do.call(files_request, inputs)
  expect_identical(daily$time, as.Date("2026-04-22"))
  expect_identical(daily$statistic, "mean")

  range <- do.call(files_request, modifyList(inputs, list(period = "range")))
  expect_identical(range$time, inputs$range)

  monthly <- do.call(
    files_request,
    modifyList(inputs, list(time_resolution = "monthly"))
  )
  expect_identical(monthly$time, as.Date("2025-03-01"))
  expect_identical(monthly$statistic, "count")

  months <- do.call(
    files_request,
    modifyList(
      inputs,
      list(time_resolution = "monthly", monthly_period = "range")
    )
  )
  expect_identical(months$time, as.Date(c("2024-11-01", "2025-02-01")))

  clim <- do.call(
    files_request,
    modifyList(inputs, list(time_resolution = "climatology"))
  )
  expect_identical(clim$time, 11L)
  expect_identical(clim$statistic, "sd")

  several <- do.call(
    files_request,
    modifyList(
      inputs,
      list(time_resolution = "climatology", clim_month = c("1", "2", "12"))
    )
  )
  expect_identical(several$time, c(1L, 2L, 12L))

  all_months <- do.call(
    files_request,
    modifyList(
      inputs,
      list(time_resolution = "climatology", clim_period = "all")
    )
  )
  expect_identical(all_months$time, 1:12)
})

test_that("check_files_request() catches a reversed date range", {
  range <- do.call(
    files_request,
    modifyList(inputs, list(period = "range", range = rev(inputs$range)))
  )
  expect_match(check_files_request(range), "before")
  expect_null(check_files_request(do.call(files_request, inputs)))
})

test_that("check_files_request() checks months", {
  months <- modifyList(
    inputs,
    list(time_resolution = "monthly", monthly_period = "range")
  )
  expect_null(check_files_request(do.call(files_request, months)))
  reversed <- modifyList(months, list(start_year = "2026"))
  expect_match(check_files_request(do.call(files_request, reversed)), "before")

  clim <- modifyList(inputs, list(time_resolution = "climatology"))
  # months of the climatology need not be in order
  several <- modifyList(clim, list(clim_month = c("12", "1")))
  expect_null(check_files_request(do.call(files_request, several)))
  # modifyList() drops NULL: no month chosen
  none <- do.call(files_request, replace(clim, "clim_month", list(NULL)))
  expect_match(check_files_request(none), "at least one month")
})

test_that("check_files_request() limits the periods downloaded", {
  daily <- modifyList(inputs, list(period = "range"))
  month <- modifyList(
    daily,
    list(range = as.Date(c("2026-03-01", "2026-03-31")))
  )
  expect_null(check_files_request(do.call(files_request, month)))
  longer <- modifyList(
    daily,
    list(range = as.Date(c("2026-03-01", "2026-04-01")))
  )
  expect_match(
    check_files_request(do.call(files_request, longer)),
    "32 days.*31 days at most"
  )

  months <- modifyList(
    inputs,
    list(
      time_resolution = "monthly",
      monthly_period = "range",
      start_year = "2025",
      start_month = "1",
      end_year = "2025",
      end_month = "12"
    )
  )
  expect_null(check_files_request(do.call(files_request, months)))
  longer <- modifyList(months, list(end_year = "2026", end_month = "1"))
  expect_match(
    check_files_request(do.call(files_request, longer)),
    "13 months.*12 months at most"
  )
})

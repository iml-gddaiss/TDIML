inputs <- list(
  variable = "sst",
  time_resolution = "daily",
  period = "date",
  date = as.Date("2026-04-22"),
  range = as.Date(c("2026-04-01", "2026-04-07")),
  year = "2025",
  month = "3",
  monthly_statistic = "count",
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

  clim <- do.call(
    files_request,
    modifyList(inputs, list(time_resolution = "climatology"))
  )
  expect_identical(clim$time, 11L)
  expect_identical(clim$statistic, "sd")
})

test_that("files_filename() names one file as is and several as a zip", {
  daily <- do.call(files_request, inputs)
  expect_identical(files_filename(daily), "sst_daily_2026-04-22.nc")
  range <- do.call(files_request, modifyList(inputs, list(period = "range")))
  expect_identical(
    files_filename(range),
    "TDIML_sst_daily_2026-04-01_2026-04-07.zip"
  )
  clim <- do.call(
    files_request,
    modifyList(inputs, list(time_resolution = "climatology"))
  )
  expect_identical(
    files_filename(clim),
    "sst_climatologystandarddeviation_11.tif"
  )
})

test_that("check_files_request() catches a reversed date range", {
  range <- do.call(
    files_request,
    modifyList(inputs, list(period = "range", range = rev(inputs$range)))
  )
  expect_match(check_files_request(range), "before")
  expect_null(check_files_request(do.call(files_request, inputs)))
})

test_that("bundle_files() zips several files", {
  dir <- withr::local_tempdir()
  paths <- file.path(dir, c("a.nc", "b.nc"))
  for (p in paths) writeLines("x", p)
  out <- file.path(dir, "out")
  bundle_files(paths, out, zip = TRUE)
  expect_setequal(zip::zip_list(out)$filename, c("a.nc", "b.nc"))
})

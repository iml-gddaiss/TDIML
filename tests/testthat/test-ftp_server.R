test_that("file_urls() builds daily, monthly, and climatology URLs", {
  withr::local_options(TDIML.file_url = "https://example.org/data")
  expect_equal(
    file_urls("sst", c("2025-12-31", "2026-01-01"), "daily", "mean"),
    c(
      "https://example.org/data/daily/sst/2025/sst_daily_2025-12-31.nc",
      "https://example.org/data/daily/sst/2026/sst_daily_2026-01-01.nc"
    )
  )
  expect_equal(
    file_urls("chl", c("2025-11-15", "2026-01-20"), "monthly", "count"),
    paste0(
      "https://example.org/data/monthly/chl/chl_monthlycount_",
      c("2025-11-01", "2025-12-01", "2026-01-01"),
      ".tif"
    )
  )
  expect_equal(
    file_urls("sss", c(3, 1), "climatology", "sd"),
    paste0(
      "https://example.org/data/climatology/sss/",
      "sss_climatologystandarddeviation_",
      c("01", "03"),
      ".tif"
    )
  )
  expect_length(file_urls("sst", NULL, "climatology", "mean"), 12)
})

test_that("tdi_download() rejects bad arguments before downloading", {
  expect_error(tdi_download("foo", "2026-04-22"), "Unknown variable")
  expect_error(tdi_download("sst", "nope"), "one date or two dates")
  expect_error(tdi_download("sst", 13, "climatology"), "from 1 to 12")
  expect_error(
    tdi_download("sst", "2026-04-22", statistic = "sd"),
    "not available"
  )
  expect_error(tdi_download("sst", "2026-04-22", "hourly"), "should be one of")
})

test_that("tdi_download() saves files and skips missing ones", {
  skip_if_offline("tdiml.que.digitaloceans.ca")
  dir <- withr::local_tempdir()
  path <- tdi_download("sst", 1, "climatology", dest_dir = dir)
  expect_equal(path, file.path(dir, "sst_climatology_01.tif"))
  expect_gt(file.size(path), 0)
  # the daily series starts on 2000-02-24
  expect_warning(
    paths <- tdi_download("sst", c("2000-02-23", "2000-02-24"), dest_dir = dir),
    "1 of 2"
  )
  expect_equal(basename(paths), "sst_daily_2000-02-24.nc")
  expect_false(file.exists(file.path(dir, "sst_daily_2000-02-23.nc")))
})

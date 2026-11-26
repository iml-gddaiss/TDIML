# fake files of the file server: 3 x 2 rasters, one value missing
fake_files <- function(dir, names, values = c(0.5, 1, 2, 4, NA, 8)) {
  paths <- file.path(dir, names)
  for (i in seq_along(paths)) {
    rst <- terra::rast(
      nrows = 2,
      ncols = 3,
      xmin = -63,
      xmax = -62,
      ymin = 48,
      ymax = 49,
      crs = "EPSG:4326",
      vals = values * i
    )
    terra::writeRaster(rst, paths[i])
  }
  paths
}

test_that("file_label() reads the date or month of a file", {
  expect_identical(
    file_label("a/sst_daily_2026-04-22.nc", "daily"),
    "2026-04-22"
  )
  expect_identical(
    file_label("sst_monthlycount_2025-03-01.tif", "monthly"),
    "2025-03"
  )
  expect_identical(
    file_label(
      c("sst_climatology_01.tif", "sst_climatologystandarddeviation_12.tif"),
      "climatology"
    ),
    c("January", "December")
  )
})

test_that("file_spec() describes the statistic shown", {
  expect_identical(file_spec("chl", "mean")$trans, "log10")
  count <- file_spec("chl", "count")
  expect_identical(count$units, "days")
  expect_identical(count$trans, "identity")
  expect_match(file_spec("sst", "sd")$long_name, "standard deviation")
})

test_that("shown_files() shows each file with a shared palette", {
  dir <- withr::local_tempdir()
  paths <- fake_files(
    dir,
    c("chl_monthly_2025-01-01.tif", "chl_monthly_2025-02-01.tif")
  )
  args <- list(
    variable = "chl",
    time_resolution = "monthly",
    statistic = "mean"
  )
  shown <- shown_files(paths, args)
  expect_identical(shown$labels, c("2025-01", "2025-02"))
  expect_equal(
    attr(shown$palette, "domain"),
    log10(c(0.5, 16)),
    tolerance = 1e-5
  )
  expect_identical(raster_coverage(shown$raster("2025-02")), 83.3)
  expect_identical(shown$file("2025-02")$name, "chl_monthly_2025-02-01.tif")
  map <- base_map() |>
    add_raster_layer(shown$raster("2025-01"), shown$palette, shown$spec)
  methods <- vapply(map$x$calls, `[[`, "", "method")
  expect_true(all(c("addRasterImage", "addLegend") %in% methods))
})

test_that("add_explored() keeps every file once, and zip_explored() zips them", {
  dir <- withr::local_tempdir()
  paths <- fake_files(
    dir,
    c("sst_climatology_01.tif", "sst_climatology_02.tif")
  )
  args <- list(
    variable = "sst",
    time_resolution = "climatology",
    statistic = "mean"
  )
  explored <- no_explored() |>
    add_explored(shown_files(paths, args)) |>
    add_explored(shown_files(paths[2], args))
  expect_identical(explored$name, basename(paths))

  out <- file.path(dir, "explored.zip")
  zip_explored(explored, out)
  expect_setequal(zip::zip_list(out)$filename, basename(paths))
})

test_that("shown_erddap() gives the netCDF file under its own name", {
  values <- structure(
    data.frame(time = as.Date(c("2026-04-02", "2026-04-01"))),
    nc_file = tempfile()
  )
  spec <- dfo_spec("sst")
  shown <- shown_erddap(values, spec)
  expect_identical(shown$labels, c("2026-04-01", "2026-04-02"))
  # the cached file is gone
  expect_null(shown$file("2026-04-01")$path)
  expect_identical(
    shown$file("2026-04-01")$name,
    "TDIML_sst_2026-04-01_2026-04-02.nc"
  )
})

test_that("neighbour_label() gives the previous and next labels", {
  labels <- c("2026-04-01", "2026-04-02", "2026-04-03")
  expect_identical(neighbour_label(labels, "2026-04-02", -1), "2026-04-01")
  expect_identical(neighbour_label(labels, "2026-04-02", 1), "2026-04-03")
  expect_null(neighbour_label(labels, "2026-04-01", -1))
  expect_null(neighbour_label(labels, "2026-04-03", 1))
  expect_null(neighbour_label(labels, "2026-05-01", 1))
  expect_null(neighbour_label(labels, NULL, 1))
})

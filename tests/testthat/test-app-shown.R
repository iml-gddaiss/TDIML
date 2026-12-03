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

test_that("add_shown() keeps data by variable and kind", {
  dir <- withr::local_tempdir()
  paths <- fake_files(
    dir,
    c(
      "chl_monthly_2025-01-01.tif",
      "chl_monthly_2025-02-01.tif",
      "chl_monthly_2025-03-01.tif",
      "sst_climatology_02.tif",
      "sst_climatology_01.tif",
      "sst_climatologystandarddeviation_01.tif"
    )
  )
  chl <- list(variable = "chl", time_resolution = "monthly", statistic = "mean")
  sst <- list(
    variable = "sst",
    time_resolution = "climatology",
    statistic = "mean"
  )
  sd <- modifyList(sst, list(statistic = "sd"))

  kept <- list() |>
    add_shown(shown_files(paths[3], chl), keep = TRUE) |>
    add_shown(shown_files(paths[4], sst), keep = TRUE) |>
    add_shown(shown_files(paths[1:2], chl), keep = TRUE) |>
    add_shown(shown_files(paths[5], sst), keep = TRUE) |>
    add_shown(shown_files(paths[6], sd), keep = TRUE)
  kinds <- shown_kinds(kept)
  expect_identical(
    kinds$key,
    c(
      "chl/file_monthly_mean",
      "sst/file_climatology_mean",
      "sst/file_climatology_sd"
    )
  )
  expect_identical(
    kind_label(kinds$kind),
    c("Monthly", "Climatology", "Climatology: standard deviation")
  )

  # same variable and kind: shown together, in chronological order
  months <- kept[["chl/file_monthly_mean"]]
  expect_identical(months$labels, c("2025-01", "2025-02", "2025-03"))
  expect_identical(months$file("2025-03")$name, "chl_monthly_2025-03-01.tif")
  expect_identical(months$file("2025-01")$name, "chl_monthly_2025-01-01.tif")
  expect_s4_class(months$raster("2025-03"), "SpatRaster")
  # values are 0.5 to 8, times 1 to 3 (see fake_files())
  expect_equal(
    attr(months$palette, "domain"),
    log10(c(0.5, 24)),
    tolerance = 1e-5
  )
  expect_identical(
    kept[["sst/file_climatology_mean"]]$labels,
    c("January", "February")
  )

  # the kind shown is kept when the variable chosen has it
  expect_identical(
    switch_variable(kinds, "sst/file_climatology_sd", "chl"),
    "chl/file_monthly_mean"
  )
  expect_identical(
    switch_variable(kinds, "chl/file_monthly_mean", "sst"),
    "sst/file_climatology_mean"
  )

  # without `keep`, only the new data
  alone <- add_shown(kept, shown_files(paths[6], sd), keep = FALSE)
  expect_named(alone, "sst/file_climatology_sd")
  expect_identical(nrow(shown_kinds(list())), 0L)
})

test_that("shown_boxes() gives the boxplot of each map", {
  dir <- withr::local_tempdir()
  paths <- fake_files(
    dir,
    c("chl_monthly_2025-01-01.tif", "chl_monthly_2025-02-01.tif")
  )
  shown <- shown_files(
    paths,
    list(variable = "chl", time_resolution = "monthly", statistic = "mean")
  )
  boxes <- shown_boxes(shown)
  expect_identical(levels(boxes$label), c("2025-01", "2025-02"))
  expect_identical(boxes$n, c(5L, 5L))
  # values 0.5, 1, 2, 4, 8 (times 2 in February), on a log scale
  expect_equal(boxes$ymin, c(0.5, 1), tolerance = 1e-5)
  expect_equal(boxes$middle, c(2, 4), tolerance = 1e-5)
  expect_equal(boxes$ymax, c(8, 16), tolerance = 1e-5)
  expect_identical(nrow(shown_boxes(shown, "2025-02")), 1L)

  p <- plot_boxes(boxes, shown$spec, highlight = "2025-02")
  expect_s3_class(p, "ggplot")
  built <- ggplot2::ggplot_build(p)$data[[1]]
  expect_identical(nrow(built), 2L)
  expect_false(built$fill[1] == built$fill[2])

  # y-axis on a log scale by default for chl (mapped on one), or as asked
  y_trans <- function(p) {
    ggplot2::ggplot_build(p)$layout$panel_scales_y[[1]]$trans$name
  }
  expect_identical(y_trans(p), "log-10")
  expect_identical(
    y_trans(plot_boxes(boxes, shown$spec, log = FALSE)),
    "identity"
  )
  expect_null(p$labels$caption)

  # values not all positive: the y-axis stays linear, and a caption says why
  boxes$ymin[1] <- 0
  p0 <- plot_boxes(boxes, shown$spec, log = TRUE)
  expect_identical(y_trans(p0), "identity")
  expect_match(p0$labels$caption, "log scale needs values above zero")
})

test_that("local_dir() finds the folder of the local files", {
  dir <- withr::local_tempdir()
  expect_identical(local_dir(dir, relative = FALSE), normalizePath(dir))
  expect_null(local_dir("", relative = FALSE))
  expect_null(local_dir(file.path(dir, "none"), relative = FALSE))
  expect_null(local_dir("no_such_folder", relative = TRUE))
  # the default config: a folder of the app's files
  expect_identical(local_dir(), normalizePath(app_sys("local_files")))
})

test_that("list_local_files() lists the files the app can show", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "sub"))
  file.create(file.path(
    dir,
    c(
      "sub/sst_daily_2026-04-22.nc",
      "chl_monthlycount_2026-04-01.tif",
      "sst_climatologystandarddeviation_12.tif",
      # unknown variable, wrong time or product, other file
      "foo_daily_2026-04-22.nc",
      "sst_daily_04.nc",
      "sst_monthly_2026-04-15.tif",
      "sst_weekly_2026-04-01.tif",
      "notes.txt"
    )
  ))
  files <- list_local_files(dir)
  expect_identical(
    basename(files$path),
    c(
      "chl_monthlycount_2026-04-01.tif",
      "sst_climatologystandarddeviation_12.tif",
      "sst_daily_2026-04-22.nc"
    )
  )
  expect_identical(files$variable, c("chl", "sst", "sst"))
  expect_identical(files$time_resolution, c("monthly", "climatology", "daily"))
  expect_identical(files$statistic, c("count", "sd", "mean"))
  expect_identical(nrow(list_local_files(withr::local_tempdir())), 0L)
})

test_that("shown_local() shows the local files by variable and kind", {
  dir <- withr::local_tempdir()
  fake_files(
    dir,
    c(
      "sst_climatology_04.tif",
      "chl_monthly_2025-01-01.tif",
      "chl_monthly_2025-02-01.tif"
    )
  )
  shown <- shown_local(list_local_files(dir))
  expect_identical(
    vapply(shown, shown_key, ""),
    c("chl/file_monthly_mean", "sst/file_climatology_mean")
  )
  expect_identical(shown[[1]]$labels, c("2025-01", "2025-02"))
  expect_identical(shown[[1]]$source, "local")
  expect_identical(
    raster_bbox(shown[[2]]$raster("April")),
    list(lng1 = -63, lat1 = 48, lng2 = -62, lat2 = 49)
  )
})

test_that("filter_local_files() keeps the files of the ranges chosen", {
  dir <- withr::local_tempdir()
  file.create(file.path(
    dir,
    c(
      "sst_daily_2026-04-01.nc",
      "sst_daily_2026-04-05.nc",
      "sst_monthly_2026-01-01.tif",
      "sst_monthlycount_2026-04-01.tif",
      "sst_climatology_04.tif"
    )
  ))
  files <- list_local_files(dir)
  expect_identical(
    files$date,
    as.Date(c(NA, "2026-04-01", "2026-04-05", "2026-01-01", "2026-04-01"))
  )
  kept <- filter_local_files(
    files,
    days = as.Date(c("2026-04-02", "2026-04-05")),
    months = as.Date(c("2026-03-01", "2026-04-01"))
  )
  expect_identical(
    basename(kept$path),
    c(
      "sst_climatology_04.tif",
      "sst_daily_2026-04-05.nc",
      "sst_monthlycount_2026-04-01.tif"
    )
  )
})

test_that("local_ranges() gives the last days and months of the local files", {
  dir <- withr::local_tempdir()
  days <- format(seq(as.Date("2026-01-01"), by = "day", length.out = 40))
  months <- format(seq(as.Date("2025-01-01"), by = "month", length.out = 15))
  file.create(file.path(
    dir,
    c(
      paste0("sst_daily_", days, ".nc"),
      paste0("sst_monthly_", months, ".tif")
    )
  ))
  ranges <- local_ranges(list_local_files(dir))
  expect_identical(ranges$days, as.Date(c("2026-01-10", "2026-02-09")))
  expect_identical(ranges$months, as.Date(c("2025-04-01", "2026-03-01")))
  # no file: around the default date
  none <- local_ranges(list_local_files(NULL))
  expect_identical(none$days[2], default_date())
})

# a 3 x 2 grid on two dates, with one missing value
fake_data <- function() {
  grid <- expand.grid(
    longitude = c(-63, -63 + 1 / 96, -63 + 2 / 96),
    latitude = c(48, 48 + 1 / 96)
  )
  out <- rbind(
    cbind(time = as.Date("2026-04-21"), grid),
    cbind(time = as.Date("2026-04-22"), grid)
  )
  out$chl <- c(0.5, 1, 2, 4, NA, 8, 1:6)
  out
}
spec <- data.frame(
  variable = "chl",
  long_name = "Chlorophyll-a concentration",
  units = "mg m-3",
  trans = "log10",
  palette = "viridis"
)

test_that("data_to_raster() builds a raster for one date", {
  rst <- data_to_raster(fake_data(), "chl", "2026-04-21")
  expect_s4_class(rst, "SpatRaster")
  expect_equal(dim(rst)[1:2], c(2, 3))
  expect_identical(sum(is.na(terra::values(rst))), 1L)
  expect_null(data_to_raster(fake_data(), "chl", "2026-01-01"))
})

test_that("data_palette() spans all dates on the variable's scale", {
  pal <- data_palette(fake_data(), "chl", "log10")
  expect_equal(attr(pal, "domain"), log10(c(0.5, 8)), tolerance = 1e-5)
  expect_null(data_palette(transform(fake_data(), chl = NA), "chl", "log10"))
})

test_that("scale_values() drops non-positive values on a log scale", {
  expect_identical(scale_values(c(0, 10, -1), "log10"), c(NA, 1, NA))
  expect_identical(scale_values(c(0, 10), "identity"), c(0, 10))
})

test_that("raster_coverage() is the share of cells with a value", {
  rst <- data_to_raster(fake_data(), "chl", "2026-04-21")
  expect_identical(raster_coverage(rst), 83.3)
  expect_identical(raster_coverage(NULL), 0)
})

test_that("add_data_layer() adds the raster and its legend", {
  map <- base_map() |> add_data_layer(fake_data(), spec, "2026-04-22")
  methods <- vapply(map$x$calls, `[[`, "", "method")
  expect_true(all(c("addRasterImage", "addLegend") %in% methods))
})

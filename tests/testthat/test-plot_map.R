grid <- function(variable, dates) {
  data <- expand.grid(
    time = as.Date(dates),
    latitude = seq(47, 49, 0.5),
    longitude = seq(-64, -61, 0.5)
  )
  data[[variable]] <- seq_len(nrow(data)) / 10
  data
}

test_that("glf_plot_map() draws one date without facets", {
  p <- glf_plot_map(grid("sst", "2026-04-22"))
  expect_s3_class(p, "ggplot")
  expect_s3_class(p$facet, "FacetNull")
  expect_equal(p$labels$subtitle, "2026-04-22")
  expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
})

test_that("glf_plot_map() facets several dates and filters on date", {
  data <- grid("chl", c("2026-04-21", "2026-04-22"))
  expect_s3_class(glf_plot_map(data)$facet, "FacetWrap")
  expect_s3_class(glf_plot_map(data, date = "2026-04-21")$facet, "FacetNull")
  expect_s3_class(ggplot2::ggplot_build(glf_plot_map(data)), "ggplot_built")
})

test_that("glf_plot_map() uses a log scale for chlorophyll-a", {
  p <- glf_plot_map(grid("chl", "2026-04-22"))
  expect_equal(p$scales$get_scales("fill")$trans$name, "log-10")
})

test_that("glf_plot_map() draws a single layer with a caption", {
  p <- glf_plot_map(grid("sst", "2026-04-22"))
  expect_length(p$layers, 1)
  expect_match(p$labels$caption, "SLGO")
})

test_that("glf_plot_map() rejects unusable data", {
  expect_error(glf_plot_map(data.frame(a = 1)), "glf_fetch")
  data <- grid("sst", "2026-04-22")
  expect_error(glf_plot_map(data, date = "2020-01-01"), "no rows")
})

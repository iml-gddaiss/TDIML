skip_if_offline("erddap.ogsl.ca")

test_that("tdi_fetch() returns known values", {
  sst <- tdi_fetch(
    "sst",
    "2026-04-22",
    latitude = c(48.5, 48.52),
    longitude = c(-62.01, -62)
  )
  cell <- sst[
    abs(sst$latitude - 48.515625) < 1e-6 &
      abs(sst$longitude + 62.005208) < 1e-5,
  ]
  expect_equal(cell$sst, -0.45332408, tolerance = 1e-6)
  expect_equal(unique(sst$time), as.Date("2026-04-22"))
})

test_that("a date in a gap is not replaced by its neighbour", {
  expect_error(
    tdi_fetch("sst", "2026-04-03", latitude = 48.5, longitude = -62),
    "closest available date"
  )
})

test_that("every variable can be fetched", {
  for (variable in tdi_datasets()$variable) {
    out <- tdi_fetch(
      variable,
      "2020-07-15",
      latitude = c(48, 48.05),
      longitude = c(-62, -61.95)
    )
    expect_named(out, c("time", "latitude", "longitude", variable))
    expect_gt(nrow(out), 0)
  }
})

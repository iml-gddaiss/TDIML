test_that("get_disclaimer() reads and caches the disclaimer", {
  disc <- get_disclaimer(refresh = TRUE)
  expect_named(disc, c("title", "agree", "html"))
  expect_false(grepl("---", as.character(disc$html), fixed = TRUE))
  expect_identical(get_disclaimer(), disc)
})

test_that("default_bbox() and default_date() read the config", {
  for (cfg in c("default", "production", "dev")) {
    withr::local_envvar(GOLEM_CONFIG_ACTIVE = cfg)
    bbox <- default_bbox()
    expect_true(bbox$lng1 < bbox$lng2 && bbox$lat1 < bbox$lat2)
    expect_s3_class(default_date(), "Date")
  }
})

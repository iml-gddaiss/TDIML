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

test_that("config_limit() reads a limit of the config", {
  expect_identical(max_days_files(), 31L)
  expect_identical(max_months_files(), 12L)
  expect_identical(config_limit("not_in_config", 5), 5L)
  local_mocked_bindings(get_golem_config = function(value) 10)
  expect_identical(max_days_files(), 10L)
  for (bad in list(0, 2.5, "a", c(1, 2))) {
    local_mocked_bindings(get_golem_config = function(value) bad)
    expect_error(config_limit("max_days_files", 31), "whole number")
  }
})

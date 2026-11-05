#' @details
#' Here add details about the package gulfwatch.
#' Download a variable with [glf_fetch()] and map it with [glf_plot_map()];
#' [glf_datasets()] lists the available variables. For example,
#' `glf_plot_map(glf_fetch("sst", "2026-04-22"))` maps sea surface temperature
#' for 22 April 2026.
#'
#' @section Options:
#' * `gulfwatch.url`: the URL of the ERDDAP server to query. Defaults to
#'   `"https://erddap.ogsl.ca/erddap/"`. See [glf_server()].
#' * `gulfwatch.info_max_age`: how long, in seconds, dataset metadata is kept
#'   in memory before it is downloaded again. Defaults to `3600` (one hour).
#'   Lower it to see newly published dates sooner, or set it to `0` to
#'   download the metadata on every call.
#'
#' Set them with [options()], for example
#' `options(gulfwatch.info_max_age = 600)` to refresh metadata every ten
#' minutes.
#'
#' @keywords internal
"_PACKAGE"

# Columns used in ggplot2::aes() by glf_plot_map().
utils::globalVariables(c("longitude", "latitude", "value", "time"))


# access to file in extdata
path_extdata <- function(...) {
  system.file("extdata", ..., package = "gulfwatch")
}

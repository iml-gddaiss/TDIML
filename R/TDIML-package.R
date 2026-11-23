#' @details
#' Here add details about the package TDIML.
#' Download a variable with [tdi_fetch()] and map it with [tdi_plot_map()];
#' [tdi_datasets()] lists the available variables. For example,
#' `tdi_plot_map(tdi_fetch("sst", "2026-04-22"))` maps sea surface temperature
#' for 22 April 2026.
#'
#' @section Options:
#' * `TDIML.url`: the URL of the ERDDAP server to query. Defaults to
#'   `"https://erddap.ogsl.ca/erddap/"`. See [tdi_server()].
#' * `TDIML.info_max_age`: how long, in seconds, dataset metadata is kept
#'   in memory before it is downloaded again. Defaults to `3600` (one hour).
#'   Lower it to see newly published dates sooner, or set it to `0` to
#'   download the metadata on every call.
#'
#' Set them with [options()], for example
#' `options(TDIML.info_max_age = 600)` to refresh metadata every ten
#' minutes.
#'
#' @keywords internal
"_PACKAGE"

# Columns used in ggplot2::aes() by tdi_plot_map().
utils::globalVariables(c("longitude", "latitude", "value", "time"))


# access to file in extdata
path_extdata <- function(...) {
  system.file("extdata", ..., package = "TDIML")
}

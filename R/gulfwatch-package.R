#' @details
#' Here add details about the package gulfwatch.
#' Download a variable with [glf_fetch()] and map it with [glf_plot_map()];
#' [glf_datasets()] lists the available variables. For example,
#' `glf_plot_map(glf_fetch("sst", "2026-04-22"))` maps sea surface temperature
#' for 22 April 2026.
#'
#' @keywords internal
"_PACKAGE"

# Columns used in ggplot2::aes() by glf_plot_map().
utils::globalVariables(c("longitude", "latitude", "value", "time"))


# access to file in extdata
path_extdata <- function(...) {
  system.file("extdata", ..., package = "gulfwatch")
}

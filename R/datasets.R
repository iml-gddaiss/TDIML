#' Registry of the available datasets
#'
#' One row per variable served by the ERDDAP server of the St. Lawrence Global
#' Observatory. Built by `data-raw/dfo_registry.R`.
#'
#' @references
#' * <https://catalogue.ogsl.ca/dataset/ca-cioos_28435c4a-f309-47d1-905c-c89e27a3d3f9?local=fr>
#'
#' @format A data frame with one row per variable and 6 columns:
#' \describe{
#'   \item{variable}{Variable name, as passed to [tdi_fetch()].}
#'   \item{dataset_id}{ERDDAP dataset identifier.}
#'   \item{long_name}{Long name of the variable.}
#'   \item{units}{Units of the variable.}
#'   \item{trans}{Scale transformation used by [tdi_plot_map()].}
#'   \item{palette}{Colour palette used to map the variable: an `option` of
#'     [viridisLite::viridis()].}
#' }
"dfo_registry"

#' List the available datasets
#'
#' @return A data frame with one row per variable: its name, ERDDAP dataset
#'   identifier, long name, units, and the scale transformation and colour
#'   palette used by [tdi_plot_map()].
#' @export
#' @examples
#' tdi_datasets()
tdi_datasets <- function() {
  TDIML::dfo_registry
}

# get line from tdi_datasets() if exists
dfo_spec <- function(variable, call = sys.call(-1)) {
  registry <- tdi_datasets()
  if (
    !is.character(variable) ||
      length(variable) != 1 ||
      !variable %in% registry$variable
  ) {
    cli::cli_abort(
      c(
        "Unknown variable: {.val {variable}}.",
        "i" = "Available variables: {.val {registry$variable}}."
      ),
      call = call
    )
  }
  registry[registry$variable == variable, , drop = FALSE]
}

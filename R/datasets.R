#' Registry of the available datasets
#'
#' One row per variable served by the ERDDAP server of the St. Lawrence Global
#' Observatory. Built by `data-raw/dfo_registry.R`.
#'
#' @references
#' * <https://catalogue.ogsl.ca/dataset/ca-cioos_28435c4a-f309-47d1-905c-c89e27a3d3f9?local=fr>
#'
#' @format A data frame with one row per variable and 5 columns:
#' \describe{
#'   \item{variable}{Variable name, as passed to [glf_fetch()].}
#'   \item{dataset_id}{ERDDAP dataset identifier.}
#'   \item{long_name}{Long name of the variable.}
#'   \item{units}{Units of the variable.}
#'   \item{trans}{Scale transformation used by [glf_plot_map()].}
#' }
"dfo_registry"

#' List the available datasets
#'
#' @return A data frame with one row per variable: its name, ERDDAP dataset
#'   identifier, long name, units, and the scale transformation used by
#'   [glf_plot_map()].
#' @export
#' @examples
#' glf_datasets()
glf_datasets <- function() {
  gulfwatch::dfo_registry
}

# get line from glf_datasets() if exists
dfo_spec <- function(variable, call = sys.call(-1)) {
  registry <- glf_datasets()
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

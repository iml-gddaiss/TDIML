#' Map satellite data
#'
#' @param data A data frame returned by [tdi_fetch()].
#' @param date Dates to draw. `NULL` draws every date in `data`. Several dates
#'   are drawn as facets.
#'
#' @return A ggplot object.
#' @export
#' @examples
#' \dontrun{
#' sst <- tdi_fetch("sst", "2026-04-22")
#' tdi_plot_map(sst)
#' }
tdi_plot_map <- function(data, date = NULL) {
  variable <- map_variable(data)
  spec <- dfo_spec(variable)
  data <- filter_dates(data, date)
  dates <- sort(unique(data$time))
  data$value <- data[[variable]]

  p <- ggplot2::ggplot(
    data,
    ggplot2::aes(x = longitude, y = latitude, fill = value)
  ) +
    ggplot2::geom_raster() +
    ggplot2::scale_fill_viridis_c(
      name = spec$units,
      transform = spec$trans,
      option = spec$palette,
      na.value = "grey85"
    ) +
    ggplot2::coord_quickmap(expand = FALSE) +
    ggplot2::labs(
      x = NULL,
      y = NULL,
      title = spec$long_name,
      caption = "Data: St. Lawrence Global Observatory (SLGO)"
    ) +
    ggplot2::theme_minimal()

  if (length(dates) > 1) {
    return(p + ggplot2::facet_wrap(~time))
  }
  p + ggplot2::labs(subtitle = format(dates))
}

map_variable <- function(data) {
  required <- c("time", "latitude", "longitude")
  variable <- intersect(
    setdiff(names(data), required),
    TDIML::dfo_registry$variable
  )
  if (!all(required %in% names(data)) || length(variable) != 1) {
    cli::cli_abort(
      "{.arg data} must come from {.fn tdi_fetch}."
    )
  }
  variable
}

filter_dates <- function(data, date) {
  if (!is.null(date)) {
    data <- data[data$time %in% as.Date(date), , drop = FALSE]
  }
  if (nrow(data) == 0) {
    cli::cli_abort("{.arg data} has no rows to draw.")
  }
  data
}

#' Map helpers
#'
#' @description `base_map()` creates the map; `add_raster_layer()` draws a
#' raster on it (see `show_layer()`), `add_data_layer()` one date of the data
#' returned by [tdi_fetch()], and `add_request_area()` the outline of the area
#' requested.
#'
#' @noRd
base_map <- function() {
  # the height is set by the output (see app_ui()), not by the widget
  leaflet::leaflet() |>
    leafem::addMouseCoordinates() |>
    # the data are drawn as tiles: in their own pane, above the basemaps
    # (tilePane, 200) so that switching basemap does not cover them, and
    # below the request area (overlayPane, 400)
    leaflet::addMapPane("data", zIndex = 300) |>
    leaflet::addProviderTiles("Esri.OceanBasemap", group = "Ocean Basemap") |>
    leaflet::addProviderTiles("OpenStreetMap", group = "OpenStreetMap") |>
    leaflet::addLayersControl(
      baseGroups = c("Ocean Basemap", "OpenStreetMap"),
      overlayGroups = c("Data", "Request area"),
      position = "bottomleft"
    ) |>
    fit_bbox(default_bbox())
}

# Fit a leaflet map (or proxy) to a bounding box (lng1, lat1, lng2, lat2).
fit_bbox <- function(map, bbox) {
  map |>
    leaflet::fitBounds(
      lng1 = bbox$lng1,
      lat1 = bbox$lat1,
      lng2 = bbox$lng2,
      lat2 = bbox$lat2
    )
}

# Outline of the area requested, in the brand colours (dark-800).
add_request_area <- function(map, bbox) {
  map |>
    leaflet::clearGroup("Request area") |>
    leaflet::addRectangles(
      lng1 = bbox$lng1,
      lat1 = bbox$lat1,
      lng2 = bbox$lng2,
      lat2 = bbox$lat2,
      group = "Request area",
      color = "#07485e",
      weight = 2,
      dashArray = "6,4",
      fill = FALSE
    )
}

# Values of the variable on the scale used for colours: log10 for the
# variables mapped on a log scale (see tdi_datasets()).
scale_values <- function(x, trans) {
  if (identical(trans, "log10")) {
    x[!is.na(x) & x <= 0] <- NA
    return(log10(x))
  }
  x
}

# Raster of one date of `data` (from tdi_fetch()), in WGS84.
data_to_raster <- function(data, variable, date) {
  day <- data[data$time == as.Date(date), , drop = FALSE]
  if (nrow(day) == 0) {
    return(NULL)
  }
  terra::rast(
    day[, c("longitude", "latitude", variable)],
    type = "xyz",
    crs = "EPSG:4326",
    digits = 4
  )
}

# Palette shared by all dates of `data`, so that maps can be compared;
# `option` is a viridisLite palette (see tdi_datasets()).
data_palette <- function(data, variable, trans, option = "viridis") {
  scaled_palette(scale_values(data[[variable]], trans), option)
}

# Palette spanning `values`, already on the scale used for colours (see
# scale_values()); NULL when there is no value.
scaled_palette <- function(values, option = "viridis") {
  values <- values[is.finite(values)]
  if (length(values) == 0) {
    return(NULL)
  }
  # widened a little: terra stores values as single precision floats, which
  # can fall just outside the range of the original values
  domain <- range(values, na.rm = TRUE)
  domain <- domain + c(-1, 1) * max(1e-6, 1e-6 * diff(domain))
  pal <- leaflet::colorNumeric(
    viridisLite::viridis(256, option = option),
    domain = domain,
    na.color = "transparent"
  )
  attr(pal, "domain") <- domain
  pal
}

# Draw one date of `data` on a leaflet map (or proxy), with its legend.
add_data_layer <- function(map, data, spec, date) {
  add_raster_layer(
    map,
    data_to_raster(data, spec$variable, date),
    data_palette(data, spec$variable, spec$trans, spec$palette),
    spec
  )
}

# Draw a raster of the values of `spec` on a leaflet map (or proxy), with its
# legend; `pal` is from scaled_palette(). Only clears the layer when the
# raster has no value.
add_raster_layer <- function(map, rst, pal, spec) {
  map <- map |>
    leaflet::clearGroup("Data") |>
    leaflet::removeControl("legend")
  if (is.null(rst) || is.null(pal) || all(is.na(terra::values(rst)))) {
    return(map)
  }
  rst[] <- scale_values(terra::values(rst), spec$trans)
  back <- if (identical(spec$trans, "log10")) function(x) 10^x else identity
  map |>
    leaflet::addRasterImage(
      rst,
      colors = pal,
      opacity = 0.85,
      group = "Data",
      method = "ngb",
      maxBytes = 32 * 1024^2,
      options = leaflet::gridOptions(pane = "data")
    ) |>
    leaflet::addLegend(
      pal = pal,
      values = attr(pal, "domain"),
      title = glue::glue("{spec$long_name} ({spec$units})"),
      position = "topright",
      layerId = "legend",
      opacity = 0.85,
      labFormat = leaflet::labelFormat(transform = back, digits = 2)
    )
}

# Share of the cells of a raster that have a value, in percent.
raster_coverage <- function(rst) {
  if (is.null(rst)) {
    return(0)
  }
  round(100 * mean(!is.na(terra::values(rst, mat = FALSE))), 1)
}

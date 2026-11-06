#' Get daily satellite data
#'
#' Downloads one variable for a period and an area. Coverage differs between
#' variables, and values are missing where clouds or ice hide the surface.
#'
#' @param variable The variable to download, one of:
#'   * `"chl"`: chlorophyll-a concentration (mg m-3);
#'   * `"mld"`: mixed layer depth (m);
#'   * `"sic"`: sea ice concentration (percent);
#'   * `"sss"`: sea surface salinity (g kg-1);
#'   * `"sst"`: sea surface temperature (degrees Celsius);
#'   * `"wsp"`: wind speed (m s-1).
#'
#'   See [glf_datasets()] for details.
#' @param time A date, or two dates giving a period. Dates can be `Date`
#'   objects or `"YYYY-MM-DD"` strings.
#' @param latitude,longitude One or two numbers giving the area, in decimal
#'   degrees. `NULL` uses the whole grid.
#' @param stride A whole number: keep every `stride`-th value. It applies to
#'   time as well as to latitude and longitude, so `stride = 2` also skips
#'   every other day.
#' @param max_cells The largest request allowed, in grid cells. A full map has
#'   about one million cells.
#'
#' @return A data frame with columns `time`, `latitude`, `longitude`, and one
#'  column named after the variable. Its attribute `nc_file` is the path to
#'  the netCDF file downloaded from the server (kept in the rerddap cache).
#'
#' @export
#' @examples
#' \dontrun{
#' glf_fetch(
#'   "sst",
#'   "2026-04-22",
#'   latitude = c(48, 49),
#'   longitude = c(-63, -62)
#' )
#' glf_fetch(
#'   "chl",
#'   c("2026-04-01", "2026-04-21"),
#'   stride = 5,
#'   latitude = c(48, 49),
#'   longitude = c(-63, -62)
#' )
#' }
glf_fetch <- function(
  variable,
  time,
  latitude = NULL,
  longitude = NULL,
  stride = 1,
  max_cells = 1e7
) {
  info <- dfo_info(variable)
  ranges <- dfo_ranges(info)
  time <- check_time(time, ranges$time)
  latitude <- check_bounds(latitude, ranges$latitude, "latitude")
  longitude <- check_bounds(longitude, ranges$longitude, "longitude")
  check_size(count_cells(time, latitude, longitude, stride), max_cells)

  out <- suppressMessages(
    # get nc files
    rerddap::griddap(
      info,
      time = as.character(time),
      latitude = latitude,
      longitude = longitude,
      fields = variable,
      stride = stride,
      fmt = "nc"
    )
  )
  # NB out$data is a dataframe; attr(out, "path") is the cached nc file
  data <- tidy_griddap(out$data, variable) |>
    keep_requested(time)
  attr(data, "nc_file") <- attr(out, "path")
  data
}


# All calls to the ERDDAP server go through this file.

#' Get the URL of the ERDDAP server
#'
#' Set the option `gulfwatch.url` to use another server.
#'
#' @return The server URL, as a string.
#' @export
#' @examples
#' glf_server()
glf_server <- function() {
  # can be set via option
  getOption("gulfwatch.url", "https://erddap.ogsl.ca/erddap/")
}


# Dataset metadata, kept in memory for `gulfwatch.info_max_age` seconds (one
# hour by default) so that new dates published by the server show up.
info_cache <- new.env(parent = emptyenv())

dfo_info <- function(variable, call = sys.call(-1)) {
  id <- dfo_spec(variable, call = call)$dataset_id
  key <- paste0(glf_server(), id)
  max_age <- getOption("gulfwatch.info_max_age", 3600) #default 1h
  hit <- info_cache[[key]]
  if (!is.null(hit)) {
    age <- Sys.time() |>
      difftime(hit$time, units = "secs") |>
      as.numeric()
    if (age < max_age) {
      return(hit$info)
    }
  }
  info <- rerddap::info(id, url = glf_server())
  info_cache[[key]] <- list(info = info, time = Sys.time())
  info
}

dfo_range <- function(info, axis) {
  meta <- info$alldata[[axis]]
  value <- meta$value[meta$attribute_name == "actual_range"]
  as.numeric(strsplit(value, ",")[[1]])
}

dfo_ranges <- function(info) {
  time <- dfo_range(info, "time")
  list(
    time = as.Date(as.POSIXct(time, origin = "1970-01-01", tz = "UTC")),
    latitude = dfo_range(info, "latitude"),
    longitude = dfo_range(info, "longitude")
  )
}

check_time <- function(time, range) {
  parsed <- tryCatch(as.Date(time), error = function(e) as.Date(NA))
  if (!length(parsed) %in% 1:2 || anyNA(parsed)) {
    cli::cli_abort("{.arg time} must be one date or two dates.")
  }
  parsed <- sort(rep_len(parsed, 2))
  if (parsed[1] < range[1] || parsed[2] > range[2]) {
    cli::cli_abort(
      "{.arg time} must be between {.val {range[1]}} and {.val {range[2]}}."
    )
  }
  parsed
}

check_bounds <- function(bounds, range, name) {
  if (is.null(bounds)) {
    return(range)
  }
  if (!is.numeric(bounds) || !length(bounds) %in% 1:2 || anyNA(bounds)) {
    cli::cli_abort("{.arg {name}} must be one or two numbers.")
  }
  bounds <- sort(rep_len(bounds, 2))
  if (bounds[1] < range[1] || bounds[2] > range[2]) {
    cli::cli_abort(
      "{.arg {name}} must be between {.val {range[1]}} and {.val {range[2]}}."
    )
  }
  bounds
}

# Upper bound on the number of cells: dates missing from a series are counted.
count_cells <- function(time, latitude, longitude, stride) {
  # Cell size of the grid shared by all datasets, in degrees.
  dfo_grid_step <- 1 / 96
  n_time <- as.numeric(diff(time)) + 1
  n_lat <- round(diff(latitude) / dfo_grid_step) + 1
  n_lon <- round(diff(longitude) / dfo_grid_step) + 1
  prod(ceiling(c(n_time, n_lat, n_lon) / stride))
}

format_count <- function(x) {
  format(x, big.mark = ",", scientific = FALSE)
}

check_size <- function(cells, max_cells) {
  if (cells > max_cells) {
    cli::cli_abort(c(
      "This request covers up to {format_count(cells)} cells, more than
       {.arg max_cells} ({format_count(max_cells)}).",
      "i" = "Narrow the request, increase {.arg stride}, or raise
             {.arg max_cells}."
    ))
  }
  invisible(cells)
}

# ERDDAP answers with the closest available date when a requested bound falls
# in a gap, which can be outside the requested range, keep_requested checks
# whether the
keep_requested <- function(data, time) {
  inside <- data$time >= time[1] & data$time <= time[2]
  if (!any(inside)) {
    cli::cli_abort(c(
      "No data between {.val {time[1]}} and {.val {time[2]}}.",
      "i" = "The closest available date is {.val {data$time[1]}}."
    ))
  }
  if (!all(inside)) {
    dropped <- sort(unique(data$time[!inside]))
    cli::cli_warn(
      "Dropped dates outside the requested range: {.val {dropped}}."
    )
  }
  data <- data[inside, , drop = FALSE]
  rownames(data) <- NULL
  data
}

tidy_griddap <- function(data, variable) {
  out <- data.frame(
    time = as.Date(substr(data$time, 1, 10)),
    latitude = as.numeric(data$latitude),
    longitude = as.numeric(data$longitude)
  )
  out[[variable]] <- as.numeric(data[[variable]])
  out
}

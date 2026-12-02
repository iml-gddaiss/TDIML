#' Get the URL of the file server
#'
#' Set the option `TDIML.file_url` to use another server.
#'
#' @return The URL of the server's data folder, as a string.
#' @export
#' @examples
#' tdi_file_server()
tdi_file_server <- function() {
  getOption("TDIML.file_url", "https://tdiml.que.digitaloceans.ca/TDIML/data/")
}

#' Download files from the file server
#'
#' Downloads the files of one variable from the file server (see
#' [tdi_file_server()]): daily netCDF files, monthly GeoTIFF files, or the
#' monthly climatology as GeoTIFF files.
#'
#' @param variable The variable to download; see [tdi_datasets()].
#' @param time What to download, depending on `time_resolution`:
#'   * `"daily"`: a date, or two dates giving a period (every day of the
#'     period);
#'   * `"monthly"`: a date, or two dates giving a period (every month of the
#'     period; the day is ignored);
#'   * `"climatology"`: months, as whole numbers from 1 to 12. Defaults to
#'     all twelve.
#'
#'   Dates can be `Date` objects or `"YYYY-MM-DD"` strings.
#' @param time_resolution One of `"daily"`, `"monthly"`, or `"climatology"`.
#' @param statistic Which files to download: `"mean"` (the default) for the
#'   values; `"count"` for the number of daily values behind each monthly
#'   mean (`"monthly"` only); `"sd"` for the standard deviation of the
#'   climatology (`"climatology"` only).
#' @param dest_dir Folder the files are saved in. Created if needed. Defaults
#'   to the session's temporary folder.
#' @param overwrite If `FALSE`, files already in `dest_dir` are not
#'   downloaded again.
#'
#' @return The paths to the downloaded files, invisibly. Files missing on the
#'   server (for example, days without data) are skipped with a warning; an
#'   error is raised when none could be downloaded.
#'
#' @export
#' @examples
#' \dontrun{
#' tdi_download("sst", "2026-04-22")
#' tdi_download("sst", c("2026-04-01", "2026-04-07"), dest_dir = "data")
#' tdi_download("chl", c("2025-01-01", "2025-06-01"), "monthly")
#' tdi_download("sst", 1:3, "climatology", statistic = "sd")
#' }
tdi_download <- function(
  variable,
  time = NULL,
  time_resolution = c("daily", "monthly", "climatology"),
  statistic = c("mean", "count", "sd"),
  dest_dir = tempdir(),
  overwrite = FALSE
) {
  time_resolution <- match.arg(time_resolution)
  statistic <- match.arg(statistic)
  # TODO moo and par missing but only placeholder available
  # TODO may revisit this
  dfo_spec(variable)
  urls <- file_urls(variable, time, time_resolution, statistic)

  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  dest <- file.path(dest_dir, basename(urls))
  todo <- overwrite | !file.exists(dest)
  if (any(todo)) {
    get_files(urls[todo], dest[todo])
  }
  invisible(dest[file.exists(dest)])
}

# URLs of the files of `variable` for `time`; see tdi_download().
file_urls <- function(variable, time, time_resolution, statistic) {
  base <- sub("/?$", "/", tdi_file_server())
  product <- file_product(time_resolution, statistic)
  switch(
    time_resolution,
    daily = {
      date <- file_dates(time, "day")
      year <- format(date, "%Y")
      glue::glue("{base}daily/{variable}/{year}/{variable}_{product}_{date}.nc")
    },
    monthly = {
      date <- file_dates(time, "month")
      glue::glue("{base}monthly/{variable}/{variable}_{product}_{date}.tif")
    },
    climatology = {
      month <- sprintf("%02d", file_months(time))
      glue::glue(
        "{base}climatology/{variable}/{variable}_{product}_{month}.tif"
      )
    }
  ) |>
    as.character()
}

# File names of the file server, {variable}_{product}_{time}: the product of
# each time resolution and statistic, and the regular expression of what
# follows it (see file_urls()).
file_products <- function() {
  data.frame(
    product = c(
      "daily",
      "monthly",
      "monthlycount",
      "climatology",
      "climatologystandarddeviation"
    ),
    time_resolution = c(
      "daily",
      "monthly",
      "monthly",
      "climatology",
      "climatology"
    ),
    statistic = c("mean", "mean", "count", "mean", "sd"),
    time = c(
      "\\d{4}-\\d{2}-\\d{2}\\.nc",
      "\\d{4}-\\d{2}-01\\.tif",
      "\\d{4}-\\d{2}-01\\.tif",
      "(0[1-9]|1[0-2])\\.tif",
      "(0[1-9]|1[0-2])\\.tif"
    )
  )
}

# Product part of file names: e.g. "monthlycount" for monthly counts.
file_product <- function(time_resolution, statistic, call = sys.call(-1)) {
  products <- file_products()
  products <- products[products$time_resolution == time_resolution, ]
  if (!statistic %in% products$statistic) {
    cli::cli_abort(
      c(
        "{.arg statistic} {.val {statistic}} is not available for
          {.val {time_resolution}} files.",
        "i" = "Use one of {.val {products$statistic}}."
      ),
      call = call
    )
  }
  products$product[products$statistic == statistic]
}

# Every day (or first of every month) from one or two dates.
file_dates <- function(time, by, call = sys.call(-1)) {
  parsed <- tryCatch(as.Date(time), error = function(e) as.Date(NA))
  if (!length(parsed) %in% 1:2 || anyNA(parsed)) {
    cli::cli_abort("{.arg time} must be one date or two dates.", call = call)
  }
  parsed <- sort(rep_len(parsed, 2))
  if (by == "month") {
    parsed <- as.Date(format(parsed, "%Y-%m-01"))
  }
  seq(parsed[1], parsed[2], by = by)
}

# Months (1 to 12) of the climatology; all of them when `time` is NULL.
file_months <- function(time, call = sys.call(-1)) {
  if (is.null(time)) {
    return(1:12)
  }
  time <- as.integer(time)
  if (anyNA(time) || any(time < 1 | time > 12)) {
    cli::cli_abort(
      "{.arg time} must be months, as whole numbers from 1 to 12.",
      call = call
    )
  }
  unique(time) |> sort()
}

# Download `urls` to `dest`. Files the server does not have are skipped with
# a warning; an error is raised when none could be downloaded.
get_files <- function(urls, dest, call = sys.call(-1)) {
  res <- curl::multi_download(
    urls,
    destfiles = dest,
    resume = FALSE,
    progress = interactive()
  )
  ok <- res$success %in% TRUE & res$status_code %in% 200L
  # failed downloads may leave a partial file or an error page behind
  unlink(dest[!ok])
  if (!any(ok)) {
    cli::cli_abort(
      c(
        "No file could be downloaded.",
        "i" = "First URL tried: {.url {urls[1]}}.",
        "x" = file_error(res[1, ])
      ),
      call = call
    )
  }
  if (!all(ok)) {
    cli::cli_warn(
      c(
        "{sum(!ok)} of {length(urls)} file{?s} could not be downloaded.",
        "i" = "Missing: {.file {basename(urls[!ok])}}."
      ),
      call = call
    )
  }
  invisible(dest[ok])
}

# Reason why one download (a row of curl::multi_download()) failed.
file_error <- function(row) {
  if (!is.na(row$error)) {
    return(row$error)
  }
  paste("HTTP status", row$status_code)
}


#' Check that the ERDDAP server is up
#'
#' Asks the server for its version, a request small enough to answer at once.
#' Used to minitor once a week whether the server is up.
#'
#' @param timeout Seconds to wait for an answer.
#'
#' @return `TRUE` if the server answered, `FALSE` otherwise, invisibly. A
#'   message says which.
#' @export
#' @examples
#' \dontrun{
#' tdi_ping()
#' }
tdi_ping <- function(timeout = 12) {
  url <- paste0(sub("/?$", "/", tdi_server()), "version")
  handle <- curl::new_handle(timeout = timeout, nobody = TRUE)
  status <- tryCatch(
    curl::curl_fetch_memory(url, handle = handle)$status_code,
    error = function(e) conditionMessage(e)
  )
  up <- identical(status, 200L)
  if (up) {
    cli::cli_inform("{.url {tdi_server()}} is up.")
  } else {
    cli::cli_inform(c(
      "x" = "{.url {tdi_server()}} is not responding.",
      "i" = if (is.numeric(status)) "HTTP status {status}." else status
    ))
  }
  invisible(up)
}

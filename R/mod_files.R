#' files UI Function
#'
#' @description A Shiny module to choose a time resolution and a time, and
#' download the files of the file server with [tdi_download()]. The variable
#' is chosen in `mod_request_ui()`.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
mod_files_ui <- function(id) {
  ns <- NS(id)
  date <- default_date()
  tagList(
    radioButtons(
      ns("time_resolution"),
      "Time resolution",
      choices = c(
        "Daily" = "daily",
        "Monthly" = "monthly",
        "Climatology" = "climatology"
      ),
      inline = TRUE
    ),
    conditionalPanel(
      "input.time_resolution == 'daily'",
      ns = ns,
      date_inputs(ns, date)
    ),
    conditionalPanel(
      "input.time_resolution == 'monthly'",
      ns = ns,
      layout_columns(
        col_widths = c(6, 6),
        selectInput(
          ns("year"),
          "Year",
          choices = rev(seq(1997, as.integer(format(Sys.Date(), "%Y")))),
          selected = format(date, "%Y")
        ),
        month_input(ns("month"), selected = as.integer(format(date, "%m")))
      ),
      radioButtons(
        ns("monthly_statistic"),
        "Statistic",
        choices = c("Mean" = "mean", "Number of days" = "count"),
        inline = TRUE
      )
    ),
    conditionalPanel(
      "input.time_resolution == 'climatology'",
      ns = ns,
      month_input(ns("clim_month"), selected = as.integer(format(date, "%m"))),
      radioButtons(
        ns("clim_statistic"),
        "Statistic",
        choices = c("Mean" = "mean", "Standard deviation" = "sd"),
        inline = TRUE
      )
    ),
    downloadButton(ns("download"), "Download data", class = "btn-primary")
  )
}

#' files Server Functions
#'
#' @param variable A reactive: the variable chosen.
#'
#' @noRd
mod_files_server <- function(id, variable) {
  moduleServer(id, function(input, output, session) {
    request <- reactive({
      files_request(
        variable = variable(),
        time_resolution = input$time_resolution,
        period = input$period,
        date = input$date,
        range = input$range,
        year = input$year,
        month = input$month,
        monthly_statistic = input$monthly_statistic,
        clim_month = input$clim_month,
        clim_statistic = input$clim_statistic
      )
    })

    output$download <- downloadHandler(
      filename = function() files_filename(request()),
      content = function(file) {
        args <- request()
        problem <- check_files_request(args)
        if (!is.null(problem)) {
          app_log("WARN", "files", "Invalid request: {problem}")
          showNotification(problem, type = "warning")
          stop(problem, call. = FALSE)
        }
        label <- files_label(args)
        app_log("INFO", "files", "Downloading {label}")
        start <- Sys.time()
        paths <- download_files(args)
        if (is.null(paths)) {
          stop("The files could not be downloaded.", call. = FALSE)
        }
        bundle_files(paths, file, zip = is_zip(files_filename(args)))
        app_log(
          "INFO",
          "files",
          "Sent {label}: {length(paths)} file(s) in {elapsed_secs(start)} s"
        )
      }
    )
  })
}

# Single date or date range, as for the ERDDAP server (see mod_request_ui()).
date_inputs <- function(ns, date) {
  tagList(
    radioButtons(
      ns("period"),
      "Time",
      choices = c("Single date" = "date", "Date range" = "range"),
      inline = TRUE
    ),
    conditionalPanel(
      "input.period == 'date'",
      ns = ns,
      dateInput(ns("date"), NULL, value = date)
    ),
    conditionalPanel(
      "input.period == 'range'",
      ns = ns,
      dateRangeInput(ns("range"), NULL, start = date - 6, end = date)
    )
  )
}

month_input <- function(id, selected) {
  selectInput(
    id,
    "Month",
    choices = stats::setNames(1:12, month.name),
    selected = selected
  )
}

# Arguments of tdi_download() from the inputs of mod_files_ui().
files_request <- function(
  variable,
  time_resolution,
  period,
  date,
  range,
  year,
  month,
  monthly_statistic,
  clim_month,
  clim_statistic
) {
  switch(
    time_resolution,
    daily = list(
      variable = variable,
      time = if (identical(period, "range")) range else date,
      time_resolution = "daily",
      statistic = "mean"
    ),
    monthly = list(
      variable = variable,
      time = as.Date(sprintf("%s-%02d-01", year, as.integer(month))),
      time_resolution = "monthly",
      statistic = monthly_statistic
    ),
    climatology = list(
      variable = variable,
      time = as.integer(clim_month),
      time_resolution = "climatology",
      statistic = clim_statistic
    )
  )
}

# Problems the user can fix, as a message; NULL when there is none.
check_files_request <- function(args) {
  if (length(args$time) == 0 || anyNA(args$time)) {
    return("Please choose a date.")
  }
  if (length(args$time) == 2 && args$time[1] > args$time[2]) {
    return("The start of the date range must come before its end.")
  }
  NULL
}

files_label <- function(args) {
  time <- paste(unique(format(args$time)), collapse = " to ")
  glue::glue(
    "{args$variable}, {args$time_resolution}, {args$statistic}, {time}"
  )
}

# Name of the file given to the user: the file itself when there is one,
# otherwise a zip archive, e.g. TDIML_sst_daily_2026-04-01_2026-04-07.zip
files_filename <- function(args) {
  urls <- tryCatch(
    file_urls(args$variable, args$time, args$time_resolution, args$statistic),
    error = function(e) character()
  )
  if (length(urls) == 1) {
    return(basename(urls))
  }
  parts <- c(
    "TDIML",
    args$variable,
    args$time_resolution,
    if (args$statistic != "mean") args$statistic,
    unique(format(args$time))
  )
  paste0(paste(parts, collapse = "_"), ".zip")
}

# Call tdi_download() into a new temporary folder; warnings and errors are
# shown to the user and logged. Returns the paths, or NULL on error.
download_files <- function(args) {
  withCallingHandlers(
    tryCatch(
      do.call(tdi_download, c(args, dest_dir = tempfile("TDIML_"))),
      error = function(e) {
        msg <- condition_text(e)
        app_log("ERROR", "files", "Download failed: {msg}")
        showNotification(
          paste("The data could not be downloaded:", msg),
          type = "error",
          duration = NULL
        )
        NULL
      }
    ),
    warning = function(w) {
      msg <- condition_text(w)
      app_log("WARN", "files", "{msg}")
      showNotification(msg, type = "warning")
      invokeRestart("muffleWarning")
    }
  )
}

is_zip <- function(filename) grepl("\\.zip$", filename)

# Zip `paths` into `file`, or copy the one file when `zip` is FALSE.
bundle_files <- function(paths, file, zip) {
  if (zip) {
    zip::zip(file, paths, mode = "cherry-pick")
  } else {
    file.copy(paths[1], file, overwrite = TRUE)
  }
  invisible(file)
}

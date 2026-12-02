#' files UI Function
#'
#' @description A Shiny module to choose a time resolution and a time,
#' download the files of the file server with [tdi_download()] to a temporary
#' folder, and show them on the map. The variable is chosen in
#' `mod_request_ui()`.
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
      date_inputs(ns, date, max_days = max_days_files())
    ),
    conditionalPanel(
      "input.time_resolution == 'monthly'",
      ns = ns,
      radioButtons(
        ns("monthly_period"),
        "Time",
        choices = c("Single month" = "month", "Month range" = "range"),
        inline = TRUE
      ),
      conditionalPanel(
        "input.monthly_period == 'month'",
        ns = ns,
        year_month_inputs(ns("year"), ns("month"), date)
      ),
      conditionalPanel(
        "input.monthly_period == 'range'",
        ns = ns,
        year_month_inputs(
          ns("start_year"),
          ns("start_month"),
          seq(
            as.Date(format(date, "%Y-%m-01")),
            by = "-2 months",
            length.out = 2
          )[2],
          prefix = "Start"
        ),
        year_month_inputs(
          ns("end_year"),
          ns("end_month"),
          date,
          prefix = "End"
        ),
        myhelptxt(glue::glue("At most {max_months_files()} months."))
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
      radioButtons(
        ns("clim_period"),
        "Time",
        choices = c("Selected months" = "months", "All months" = "all"),
        inline = TRUE
      ),
      conditionalPanel(
        "input.clim_period == 'months'",
        ns = ns,
        month_input(
          ns("clim_month"),
          selected = as.integer(format(date, "%m")),
          label = NULL,
          multiple = TRUE
        )
      ),
      radioButtons(
        ns("clim_statistic"),
        "Statistic",
        choices = c("Mean" = "mean", "Standard deviation" = "sd"),
        inline = TRUE
      )
    ),
    # disabled, with a spinner, while the files download
    input_task_button(
      ns("fetch"),
      label = "Show data",
      icon = icon("eye"),
      label_busy = "Downloading...",
      type = "primary"
    )
  )
}

#' files Server Functions
#'
#' @description Sets `r$new` (see `shown_files()`).
#'
#' @param variable A reactive: the variable chosen.
#' @param r The app's reactiveValues.
#'
#' @noRd
mod_files_server <- function(id, variable, r) {
  moduleServer(id, function(input, output, session) {
    request <- reactive({
      files_request(
        variable = variable(),
        time_resolution = input$time_resolution,
        period = input$period,
        date = input$date,
        range = input$range,
        monthly_period = input$monthly_period,
        year = input$year,
        month = input$month,
        start_year = input$start_year,
        start_month = input$start_month,
        end_year = input$end_year,
        end_month = input$end_month,
        monthly_statistic = input$monthly_statistic,
        clim_period = input$clim_period,
        clim_month = input$clim_month,
        clim_statistic = input$clim_statistic
      )
    })

    observeEvent(input$fetch, {
      args <- request()
      problem <- check_files_request(args)
      if (!is.null(problem)) {
        app_log("WARN", "files", "Invalid request: {problem}")
        showNotification(problem, type = "warning")
        return(invisible())
      }
      label <- files_label(args)
      app_log("INFO", "files", "Downloading {label}")
      start <- Sys.time()
      paths <- download_files(args)
      if (is.null(paths)) {
        return(invisible())
      }
      app_log(
        "INFO",
        "files",
        "Downloaded {label}: {length(paths)} file(s) in {elapsed_secs(start)} s"
      )
      shown <- shown_files(paths, args)
      r$new <- shown
    })
  })
}

# Longest periods downloaded (or read, for local files) at once: days of a
# date range and months of a month range of files (config `max_days_files`
# and `max_months_files`), and days of a date range from the ERDDAP server.
max_days_files <- function() config_limit("max_days_files", 31)
max_months_files <- function() config_limit("max_months_files", 12)
max_days_erddap <- function() 7

# Number of days of a date range, both ends included.
n_days <- function(range) {
  as.integer(diff(as.Date(range))) + 1L
}

# Number of months of a month range, both ends included.
n_months <- function(range) {
  length(seq(range[1], range[2], by = "month"))
}

# Single date or date range (of `max_days` days at most), as for the ERDDAP
# server (see mod_request_ui()).
date_inputs <- function(ns, date, max_days) {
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
      dateRangeInput(ns("range"), NULL, start = date - 6, end = date),
      myhelptxt(glue::glue("At most {max_days} days."))
    )
  )
}

# One month or several (`multiple`), as numbers from 1 to 12.
month_input <- function(id, selected, label = "Month", multiple = FALSE) {
  selectInput(
    id,
    label,
    choices = stats::setNames(1:12, month.name),
    selected = selected,
    multiple = multiple
  )
}

# Year and month of a monthly file, side by side; `date` gives the defaults.
year_month_inputs <- function(year_id, month_id, date, prefix = NULL) {
  layout_columns(
    col_widths = c(6, 6),
    selectInput(
      year_id,
      to_sentence(prefix, "Year"),
      choices = rev(seq(1997, as.integer(format(Sys.Date(), "%Y")))),
      selected = format(date, "%Y")
    ),
    month_input(
      month_id,
      selected = as.integer(format(date, "%m")),
      label = to_sentence(prefix, "Month")
    )
  )
}

# "Year", or "Start year" with a prefix.
to_sentence <- function(prefix, label) {
  if (is.null(prefix)) {
    return(label)
  }
  paste(prefix, tolower(label))
}

# First day of a month, from the values of year_month_inputs(); NA when one
# is missing.
month_date <- function(year, month) {
  if (length(year) != 1 || length(month) != 1) {
    return(as.Date(NA))
  }
  as.Date(sprintf("%s-%02d-01", year, as.integer(month)))
}

# Arguments of tdi_download() from the inputs of mod_files_ui().
files_request <- function(
  variable,
  time_resolution,
  period,
  date,
  range,
  monthly_period,
  year,
  month,
  start_year,
  start_month,
  end_year,
  end_month,
  monthly_statistic,
  clim_period,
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
      time = if (identical(monthly_period, "range")) {
        c(month_date(start_year, start_month), month_date(end_year, end_month))
      } else {
        month_date(year, month)
      },
      time_resolution = "monthly",
      statistic = monthly_statistic
    ),
    climatology = list(
      variable = variable,
      time = if (identical(clim_period, "all")) {
        1:12
      } else {
        as.integer(clim_month)
      },
      time_resolution = "climatology",
      statistic = clim_statistic
    )
  )
}

# Problems the user can fix, as a message; NULL when there is none.
check_files_request <- function(args) {
  if (length(args$time) == 0 || anyNA(args$time)) {
    return(switch(
      args$time_resolution,
      daily = "Please choose a date.",
      monthly = "Please choose a month.",
      climatology = "Please choose at least one month."
    ))
  }
  if (args$time_resolution == "climatology") {
    return(NULL)
  }
  if (length(args$time) == 2 && args$time[1] > args$time[2]) {
    return(switch(
      args$time_resolution,
      daily = "The start of the date range must come before its end.",
      monthly = "The start of the month range must come before its end."
    ))
  }
  if (args$time_resolution == "daily" && length(args$time) == 2) {
    return(check_n_days(args$time, max_days_files()))
  }
  if (length(args$time) == 2 && n_months(args$time) > max_months_files()) {
    return(glue::glue(
      "The month range covers {n_months(args$time)} months: please choose ",
      "{max_months_files()} months at most."
    ))
  }
  NULL
}

# Message when a date range (start before end) covers more than `max_days`
# days; NULL otherwise.
check_n_days <- function(range, max_days) {
  if (n_days(range) <= max_days) {
    return(NULL)
  }
  as.character(glue::glue(
    "The date range covers {n_days(range)} days: please choose {max_days} ",
    "days at most."
  ))
}

files_label <- function(args) {
  time <- if (args$time_resolution == "climatology") {
    if (length(args$time) == 12) "all months" else toString(args$time)
  } else {
    paste(unique(format(args$time)), collapse = " to ")
  }
  glue::glue(
    "{args$variable}, {args$time_resolution}, {args$statistic}, {time}"
  )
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

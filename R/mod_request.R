#' request UI Function
#'
#' @description A Shiny module to choose a server and a variable. From the
#' file server, files are downloaded with `mod_files_ui()`; from the ERDDAP
#' server, an area and a date or a period are chosen, and the data downloaded
#' with [tdi_fetch()] and mapped. With local files, no dataset is requested:
#' only the file explorer is shown (reading the files is not done yet).
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
mod_request_ui <- function(id) {
  ns <- NS(id)
  reg <- tdi_datasets()
  bbox <- default_bbox()
  date <- default_date()
  tagList(
    radioButtons(
      ns("server"),
      "Server",
      choices = c(
        "File server" = "file",
        "ERDDAP server" = "erddap",
        "Local files" = "local"
      ),
      inline = TRUE
    ),
    # local files need no dataset
    conditionalPanel(
      "input.server != 'local'",
      ns = ns,
      selectInput(
        ns("variable"),
        "Variable",
        choices = stats::setNames(reg$variable, reg$long_name),
        selected = "sst"
      )
    ),
    conditionalPanel(
      "input.server == 'file'",
      ns = ns,
      mod_files_ui(ns("files"))
    ),
    conditionalPanel(
      "input.server == 'erddap'",
      ns = ns,
      date_inputs(ns, date, max_days = max_days_erddap()),
      # stride input disabled for now: requests use stride = 1 (see server)
      # numericInput(ns("stride"), "Stride", value = 1, min = 1, step = 1),
      # myhelptxt(
      #   "Keep every n-th value: 2 halves the resolution, and also skips every other day."
      # ),
      # disabled, with a spinner, while the data download
      input_task_button(
        ns("fetch"),
        label = "Show data",
        icon = icon("eye"),
        label_busy = "Downloading...",
        type = "primary"
      ),
      # area of the request: the whole grid by default (see `map_bbox`)
      accordion(
        open = FALSE,
        accordion_panel(
          "Advanced parameters",
          tags$label(class = "control-label", "Longitude (decimal degrees)"),
          layout_columns(
            col_widths = c(6, 6),
            numericInput(ns("lon_min"), "West", bbox$lng1, step = 0.5),
            numericInput(ns("lon_max"), "East", bbox$lng2, step = 0.5)
          ),
          tags$label(class = "control-label", "Latitude (decimal degrees)"),
          layout_columns(
            col_widths = c(6, 6),
            numericInput(ns("lat_min"), "South", bbox$lat1, step = 0.5),
            numericInput(ns("lat_max"), "North", bbox$lat2, step = 0.5)
          )
        )
      )
    )
  )
}

#' request Server Functions
#'
#' @description Sets `r$new` (see `shown_erddap()` and `shown_files()`). Returns a reactive: the area
#' requested (lng1, lat1, lng2, lat2), or `NULL` when a coordinate is missing.
#'
#' @noRd
mod_request_server <- function(id, r) {
  moduleServer(id, function(input, output, session) {
    mod_files_server("files", variable = reactive(input$variable), r = r)

    area <- reactive({
      request_area(input$lon_min, input$lon_max, input$lat_min, input$lat_max)
    })

    observeEvent(input$fetch, {
      args <- list(
        variable = input$variable,
        time = if (input$period == "date") input$date else input$range,
        longitude = c(input$lon_min, input$lon_max),
        latitude = c(input$lat_min, input$lat_max),
        stride = input$stride %||% 1
      )
      problem <- check_request(args)
      if (!is.null(problem)) {
        app_log("WARN", "data", "Invalid request: {problem}")
        showNotification(problem, type = "warning")
        return(invisible())
      }
      app_log("INFO", "data", "Downloading {request_label(args)}")
      start <- Sys.time()
      values <- fetch_data(args)
      if (is.null(values)) {
        return(invisible())
      }
      app_log(
        "INFO",
        "data",
        "Downloaded {request_label(args)}: {nrow(values)} cells in {elapsed_secs(start)} s"
      )
      shown <- shown_erddap(values, dfo_spec(args$variable))
      r$new <- shown
    })

    area
  })
}

# Bounding box of the area requested; NULL when a coordinate is missing.
request_area <- function(lon_min, lon_max, lat_min, lat_max) {
  coords <- c(lon_min, lon_max, lat_min, lat_max)
  if (length(coords) != 4 || anyNA(coords)) {
    return(NULL)
  }
  list(
    lng1 = min(lon_min, lon_max),
    lat1 = min(lat_min, lat_max),
    lng2 = max(lon_min, lon_max),
    lat2 = max(lat_min, lat_max)
  )
}

# Problems the user can fix before the request is sent, as a message; NULL
# when there is none. Ranges are checked by tdi_fetch() against the server.
check_request <- function(args) {
  if (anyNA(c(args$longitude, args$latitude))) {
    return("Please fill in all four coordinates.")
  }
  if (length(args$time) == 0 || anyNA(args$time)) {
    return("Please choose a date.")
  }
  if (length(args$time) == 2 && args$time[1] > args$time[2]) {
    return("The start of the date range must come before its end.")
  }
  if (length(args$time) == 2) {
    too_long <- check_n_days(args$time, max_days_erddap())
    if (!is.null(too_long)) {
      return(too_long)
    }
  }
  stride <- args$stride
  if (length(stride) != 1 || is.na(stride) || stride < 1 || stride %% 1 != 0) {
    return("The stride must be a whole number, 1 or more.")
  }
  NULL
}

request_label <- function(args) {
  sprintf(
    "%s, %s, lon [%s], lat [%s], stride %s",
    args$variable,
    paste(unique(format(args$time)), collapse = " to "),
    paste(args$longitude, collapse = ", "),
    paste(args$latitude, collapse = ", "),
    args$stride
  )
}

# Call tdi_fetch(); warnings and errors are shown to the user and logged.
# Returns the data, or NULL on error.
fetch_data <- function(args) {
  withCallingHandlers(
    tryCatch(
      do.call(tdi_fetch, args),
      error = function(e) {
        msg <- condition_text(e)
        app_log("ERROR", "data", "Download failed: {msg}")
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
      app_log("WARN", "data", "{msg}")
      showNotification(msg, type = "warning")
      invokeRestart("muffleWarning")
    }
  )
}

# Message of a condition, as plain text: drop the bullet that starts each line
# (!, i, x, v, *, >) that cli adds, then join the lines.
condition_text <- function(cnd) {
  cli::ansi_strip(conditionMessage(cnd)) |>
    strsplit("\n") |>
    unlist() |>
    trimws() |>
    sub(pattern = "^[!ixv*>\u2139\u2716\u2714\u2022] ", replacement = "") |>
    paste(collapse = " ")
}

#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'
#' @noRd
app_server <- function(input, output, session) {
  app_log("INFO", "session", "Started")

  r <- reactiveValues(
    # data just downloaded (see shown_erddap()), set by the request module
    new = NULL,
    # data kept (see add_shown()), the name of those shown on the map, and
    # those data
    datasets = list(),
    current = NULL,
    data = NULL,
    # all files downloaded
    explored = no_explored(),
    disclaimer_agreed = FALSE
  )

  # disclaimer
  mod_dialog_disclaimers_server("show_dialog", r)

  # request: sets r$new and returns the area requested and the server chosen
  request <- mod_request_server("request", r)
  area <- request$area

  # local files: read when the option is chosen, and on "Apply range" (files
  # added since are listed), within the ranges of the data explorer
  load_local <- function() {
    days <- input$local_days
    months <- c(
      month_date(input$local_start_year, input$local_start_month),
      month_date(input$local_end_year, input$local_end_month)
    )
    problem <- check_local_ranges(days, months)
    if (!is.null(problem)) {
      app_log("WARN", "local", "Invalid request: {problem}")
      showNotification(problem, type = "warning")
      return(invisible())
    }
    shown <- read_local(days, months)
    if (length(shown) > 0) {
      r$new <- shown
    }
  }
  observeEvent(request$server(), {
    req(request$server() == "local")
    load_local()
  })
  observeEvent(input$local_apply, load_local())

  # time resolution of the local files shown, to show its range ("" for
  # other data)
  output$local_resolution <- reactive({
    if (identical(r$data$source, "local")) r$data$time_resolution else ""
  })
  outputOptions(output, "local_resolution", suspendWhenHidden = FALSE)

  # map
  output$map <- leaflet::renderLeaflet(base_map())
  map_proxy <- function() leaflet::leafletProxy("map", session = session)

  # outline of the area requested, updated as coordinates are typed
  observe({
    req(area())
    map_proxy() |> add_request_area(area())
  })

  # a new download replaces the data kept, or is added to them ("Keep
  # previous data"); its first date (or month) is shown. The data of the
  # local folder (a list of data, see shown_local()) replace the data kept
  # and the files explored, so that the zip holds only the files read; the
  # data shown stay the same kind when the local files have it (new range).
  first_label <- NULL
  observeEvent(r$new, {
    news <- if (is.null(r$new$source)) r$new else list(r$new)
    new <- news[[1]]
    keep <- isTRUE(input$keep_data) && new$source != "local"
    if (new$source == "local") {
      r$explored <- no_explored()
    }
    for (one in news) {
      r$explored <- add_explored(r$explored, one)
      r$datasets <- add_shown(r$datasets, one, keep = keep)
      keep <- TRUE
    }
    same <- new$source == "local" &&
      identical(r$data$source, "local") &&
      isTRUE(r$current %in% names(r$datasets))
    if (same) {
      # keeps the date shown when it is still in the range
      first_label <<- NULL
      return(invisible())
    }
    first_label <<- new$labels[1]
    r$current <- shown_key(new)
    # files from the file server cover the whole grid
    bbox <- switch(
      new$source,
      erddap = area(),
      local = raster_bbox(new$raster(new$labels[1])),
      NULL
    )
    map_proxy() |> fit_bbox(bbox %||% default_bbox())
  })

  observe({
    req(r$current)
    r$data <- r$datasets[[r$current]]
  })

  # which of the data kept are shown: "Variable" and "Time resolution" list
  # what was downloaded, when there are several kinds
  output$several_kinds <- reactive(length(r$datasets) > 1)
  outputOptions(output, "several_kinds", suspendWhenHidden = FALSE)

  observe({
    req(r$current)
    kinds <- shown_kinds(r$datasets)
    variable <- kinds$variable[kinds$key == r$current]
    variables <- unique(kinds$variable)
    reg <- tdi_datasets()
    updateSelectInput(
      session,
      "variable_shown",
      choices = stats::setNames(
        variables,
        reg$long_name[match(variables, reg$variable)]
      ),
      selected = variable
    )
    same <- kinds[kinds$variable == variable, ]
    updateSelectInput(
      session,
      "resolution_shown",
      choices = stats::setNames(same$key, kind_label(same$kind)),
      selected = r$current
    )
  })

  observeEvent(input$variable_shown, {
    kinds <- shown_kinds(r$datasets)
    req(
      input$variable_shown %in% kinds$variable,
      input$variable_shown != kinds$variable[kinds$key == r$current]
    )
    r$current <- switch_variable(kinds, r$current, input$variable_shown)
    app_log("INFO", "map", "Showing {r$current}")
  })

  observeEvent(input$resolution_shown, {
    req(
      input$resolution_shown %in% names(r$datasets),
      input$resolution_shown != r$current
    )
    r$current <- input$resolution_shown
    app_log("INFO", "map", "Showing {r$current}")
  })

  # list the dates (or months) of the data shown: the first one of a new
  # download; else the date shown stays when the data have it
  observeEvent(r$data, {
    labels <- r$data$labels
    selected <- c(first_label, intersect(input$date_shown, labels), labels)[1]
    first_label <<- NULL
    updateSelectInput(
      session,
      "date_shown",
      choices = labels,
      selected = selected
    )
  })

  # raster of the date shown
  shown_raster <- reactive({
    req(r$data, input$date_shown %in% r$data$labels)
    r$data$raster(input$date_shown)
  })

  observeEvent(shown_raster(), {
    map_proxy() |>
      add_raster_layer(shown_raster(), r$data$palette, r$data$spec)
    app_log(
      "DEBUG",
      "map",
      "Showing {r$data$spec$variable} on {input$date_shown}"
    )
  })

  output$data_summary <- renderUI({
    if (is.null(r$data)) {
      return(myhelptxt(
        "Choose a server, a variable, and a time, then click Show data."
      ))
    }
    myhelptxt(sprintf(
      "%s, %s: %s%% of the cells have a value (clouds, ice, and land leave gaps).",
      r$data$spec$long_name,
      input$date_shown,
      raster_coverage(shown_raster())
    ))
  })

  # boxplot of the values of the map shown, or one boxplot per date available
  # (the date shown stands out)
  all_boxes <- reactive({
    req(r$data)
    withProgress(shown_boxes(r$data), message = "Reading the data...")
  })

  # "Log scale" follows the scale of the map when the variable shown changes;
  # the user can then tick or untick it
  observeEvent(list(r$data$spec$variable, r$data$spec$trans), {
    updateCheckboxInput(
      session,
      "plot_log",
      value = identical(r$data$spec$trans, "log10")
    )
  })

  # boxes plotted: of the date shown, or of all dates ("Show all available
  # dates"); NULL when the data shown have no value
  plotted_boxes <- reactive({
    req(r$data, input$date_shown %in% r$data$labels)
    if (isTRUE(input$plot_all)) {
      all_boxes()
    } else {
      shown_boxes(r$data, input$date_shown)
    }
  })

  # "Log scale" is offered only when the boxes plotted can be drawn on one
  # (values above zero only)
  log_possible <- reactive({
    boxes <- plotted_boxes()
    !is.null(boxes) && all(boxes$ymin > 0)
  })
  output$log_possible <- reactive(log_possible())
  outputOptions(output, "log_possible", suspendWhenHidden = FALSE)

  output$boxplot <- renderPlot(
    {
      validate(need(
        r$data,
        "Choose a server, a variable, and a time, then click Show data."
      ))
      boxes <- plotted_boxes()
      validate(need(boxes, "The data shown have no value."))
      plot_boxes(
        boxes,
        r$data$spec,
        highlight = if (nrow(boxes) > 1) input$date_shown,
        dark = identical(input$dark_mode, "dark"),
        # the checkbox is hidden when a log scale is not possible
        log = isTRUE(input$plot_log) && log_possible()
      )
    },
    bg = "transparent"
  )

  # previous and next maps, in the order of "Date shown" (chronological);
  # only when there are several
  output$several_maps <- reactive(length(r$data$labels) > 1)
  outputOptions(output, "several_maps", suspendWhenHidden = FALSE)

  show_neighbour <- function(step) {
    label <- neighbour_label(r$data$labels, input$date_shown, step)
    req(label)
    updateSelectInput(session, "date_shown", selected = label)
  }
  observeEvent(input$map_previous, show_neighbour(-1))
  observeEvent(input$map_next, show_neighbour(1))

  # no previous map before the first one, no next map after the last one
  observe({
    req(length(r$data$labels) > 1, input$date_shown %in% r$data$labels)
    labels <- r$data$labels
    updateActionButton(
      session,
      "map_previous",
      disabled = is.null(neighbour_label(labels, input$date_shown, -1))
    )
    updateActionButton(
      session,
      "map_next",
      disabled = is.null(neighbour_label(labels, input$date_shown, 1))
    )
  })

  # downloads: the file of the data shown (for the ERDDAP server, the netCDF
  # file of all dates), and all files downloaded in the session
  shown_file <- reactive({
    req(r$data, input$date_shown %in% r$data$labels)
    file <- r$data$file(input$date_shown)
    req(file$path)
    file
  })

  output$download_ui <- renderUI({
    req(shown_file())
    div(
      class = "d-flex flex-wrap justify-content-end gap-2",
      downloadButton(
        "download_data",
        "Download data shown",
        class = "btn-primary"
      ),
      downloadButton(
        "download_all",
        "Download all explored data (zip)",
        class = "btn-outline-primary"
      )
    )
  })

  output$download_data <- downloadHandler(
    filename = function() shown_file()$name,
    content = function(file) {
      file.copy(shown_file()$path, file)
      app_log("INFO", "data", "Sent {shown_file()$name} to the user")
    }
  )

  output$download_all <- downloadHandler(
    filename = function() {
      paste0("TDIML_explored_", format(Sys.time(), "%Y%m%d-%H%M%S"), ".zip")
    },
    content = function(file) {
      zip_explored(r$explored, file)
      app_log(
        "INFO",
        "data",
        "Sent {nrow(r$explored)} explored file(s) to the user"
      )
    },
    contentType = "application/zip"
  )

  observeEvent(input$reset_view, {
    map_proxy() |> fit_bbox(default_bbox())
    app_log("INFO", "map", "Reset view")
  })

  onSessionEnded(function() {
    app_log("INFO", "session", "Ended", session = session)
  })
}

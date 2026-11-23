#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'
#' @noRd
app_server <- function(input, output, session) {
  app_log("INFO", "session", "Started")

  r <- reactiveValues(
    # data shown on the map (see shown_erddap()), and all files downloaded
    data = NULL,
    explored = no_explored(),
    disclaimer_agreed = FALSE
  )

  # disclaimer
  mod_dialog_disclaimers_server("show_dialog", r)

  # request: sets r$data and returns the area requested
  area <- mod_request_server("request", r)

  # map
  output$map <- leaflet::renderLeaflet(base_map())
  map_proxy <- function() leaflet::leafletProxy("map", session = session)

  # outline of the area requested, updated as coordinates are typed
  observe({
    req(area())
    map_proxy() |> add_request_area(area())
  })

  # a new download: list its dates (or months), showing the first one
  observeEvent(r$data, {
    updateSelectInput(
      session,
      "date_shown",
      choices = r$data$labels,
      selected = r$data$labels[1]
    )
    # files from the file server cover the whole grid
    bbox <- if (r$data$source == "erddap") area() else NULL
    map_proxy() |> fit_bbox(bbox %||% default_bbox())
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
      class = "d-flex flex-wrap gap-2",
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

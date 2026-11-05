#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'
#' @noRd
app_server <- function(input, output, session) {
  app_log("INFO", "session", "Started")

  r <- reactiveValues(
    data = NULL,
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

  # a new download: list its dates, showing the first one
  observeEvent(r$data, {
    dates <- format(sort(unique(r$data$values$time)))
    updateSelectInput(session, "date_shown", choices = dates, selected = dates[1])
    map_proxy() |> fit_bbox(area() %||% default_bbox())
  })

  observeEvent(list(r$data, input$date_shown), {
    req(r$data, nzchar(input$date_shown))
    map_proxy() |> add_data_layer(r$data$values, r$data$spec, input$date_shown)
    app_log("DEBUG", "map", "Showing {r$data$spec$variable} on {input$date_shown}")
  })

  output$data_summary <- renderUI({
    if (is.null(r$data)) {
      return(myhelptxt("Choose a variable, an area, and a time, then click Get data."))
    }
    req(nzchar(input$date_shown))
    myhelptxt(sprintf(
      "%s on %s: %s%% of the cells have a value (clouds, ice, and land leave gaps).",
      r$data$spec$long_name,
      input$date_shown,
      coverage(r$data$values, r$data$spec$variable, input$date_shown)
    ))
  })

  observeEvent(input$reset_view, {
    map_proxy() |> fit_bbox(default_bbox())
    app_log("INFO", "map", "Reset view")
  })

  onSessionEnded(function() {
    app_log("INFO", "session", "Ended", session = session)
  })
}

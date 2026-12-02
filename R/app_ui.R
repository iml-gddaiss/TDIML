#' The application user interface
#'
#' @param request Internal parameter for `{shiny}`.
#'
#' @noRd
app_ui <- function(request) {
  tagList(
    # Leave this function for adding external resources
    golem_add_external_resources(),
    # Your application UI logic
    page_navbar(
      id = "tabset_main",
      title = insileco_brand(
        paste("TDIML", utils::packageVersion("TDIML"))
      ),
      window_title = "TDIML",
      # Colours and fonts come from the inSileco stylesheet
      theme = bs_theme(version = 5),
      header = insileco_css(),
      sidebar = sidebar(
        width = 360,
        mod_request_ui("request"),
        # the next download is added to the data explored, not replacing them;
        # nothing is downloaded from local files
        conditionalPanel(
          "input['request-server'] != 'local'",
          checkboxInput("keep_data", "Keep previous data", value = FALSE)
        ),
        hr(),
        h3("Data explorer"),
        # which of the data kept are shown, when there are several kinds
        conditionalPanel(
          "output.several_kinds",
          selectInput("variable_shown", "Variable", choices = NULL),
          selectInput("resolution_shown", "Time resolution", choices = NULL)
        ),
        # local files: range of the time resolution shown
        local_range_inputs(),
        selectInput("date_shown", "Date shown", choices = NULL),
        uiOutput("data_summary"),
        actionButton("reset_view", "Reset view", icon = icon("rotate-left"))
      ),
      nav_panel(
        title = "Map",
        icon = icon("map"),
        # fills the page body (the nav panel is fillable); see extra.css for
        # the minimum height on small screens
        leaflet::leafletOutput("map", height = "100%"),
        # once some data are downloaded: previous and next maps on the left
        # (when there are several), files of the data shown on the right
        div(
          class = "map-toolbar pt-2 d-flex flex-wrap align-items-center gap-2",
          conditionalPanel(
            "output.several_maps",
            div(
              class = "btn-group",
              role = "group",
              `aria-label` = "Map shown",
              actionButton(
                "map_previous",
                "Previous",
                icon = icon("chevron-left"),
                class = "btn-outline-primary"
              ),
              actionButton(
                "map_next",
                tagList("Next", icon("chevron-right")),
                class = "btn-outline-primary"
              )
            )
          ),
          div(class = "map-downloads ms-auto", uiOutput("download_ui"))
        )
      ),
      nav_panel(
        title = "Plot",
        icon = icon("chart-simple"),
        plotOutput("boxplot", height = "100%"),
        div(
          class = "d-flex flex-wrap gap-4",
          # boxplot of the values of the map shown, or of all dates available
          checkboxInput("plot_all", "Show all available dates", value = FALSE),
          # y-axis on a log scale; ticked by default for the variables mapped
          # on a log scale, and shown only when the values plotted are all
          # above zero (see the server)
          conditionalPanel(
            "output.log_possible",
            checkboxInput("plot_log", "Log scale", value = FALSE)
          )
        ),
        myhelptxt(
          "Values of the whole map. Whiskers extend to the most extreme value within 1.5 times the height of the box; values beyond are not shown."
        )
      ),
      nav_spacer(),
      nav_item(input_dark_mode(id = "dark_mode", mode = "light")),
      footer = tags$footer(
        class = "insileco-footer container-fluid",
        "inSileco | Data: St. Lawrence Global Observatory (SLGO)"
      )
    )
  )
}

#' Add external resources to the application
#'
#' This function is internally used to add external
#' resources inside the Shiny application.
#'
#' @importFrom golem add_resource_path activate_js favicon bundle_resources
#' @noRd
golem_add_external_resources <- function() {
  add_resource_path(
    "www",
    app_sys("app/www")
  )
  # inSileco brand assets (stylesheet, fonts, logos, icons)
  add_resource_path(
    "insileco",
    app_sys("app/insileco")
  )

  tags$head(
    favicon(ext = "svg"),
    bundle_resources(
      path = app_sys("app/www"),
      app_title = "TDIML App"
    )
  )
}

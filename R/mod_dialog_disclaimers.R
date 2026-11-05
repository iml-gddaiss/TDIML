mod_dialog_disclaimers_server <- function(id, r) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    disclaimer <- get_disclaimer()
    query_modal <- modalDialog(
      title = disclaimer$title,
      HTML(disclaimer$html),
      easyClose = FALSE,
      size = "xl",
      footer = tagList(
        checkboxInput(
          ns("agreed"),
          disclaimer$agree,
          value = FALSE,
          width = "90%"
        ),
        actionButton(ns("dismiss"), "OK")
      )
    )

    # Show the modal on startup
    showModal(query_modal)

    # Close the modal once the user has agreed
    observeEvent(input$dismiss, {
      if (input$agreed) {
        removeModal()
        r$disclaimer_agreed <- TRUE
        app_log("INFO", "disclaimer", "Accepted")
      } else {
        app_log("DEBUG", "disclaimer", "Not accepted: box not checked")
        showNotification(
          "Please check the box to confirm you have read the disclaimer.",
          type = "warning"
        )
      }
    })
  })
}

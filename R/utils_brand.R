#' inSileco brand helpers
#'
#' @description The brand stylesheet, fonts, logos, and icons live in
#' `inst/app/insileco/` and are served under the `insileco/` resource path
#' (see `golem_add_external_resources()`). They are kept outside `www/` so
#' that golem does not also load the stylesheet before Bootstrap.
#'
#' @noRd

# Logo and app name for the navbar. Each logo is included twice; the
# stylesheet shows the blue one in light mode and the white one in dark mode.
insileco_brand <- function(app_name) {
  tags$span(
    class = "insileco-brand",
    tags$img(
      class = "insileco-logo insileco-on-light",
      alt = "inSileco",
      src = "insileco/img/insileco-logo-horizontal-bleu.svg"
    ),
    tags$img(
      class = "insileco-logo insileco-on-dark",
      alt = "inSileco",
      src = "insileco/img/insileco-logo-horizontal-blanc.svg"
    ),
    tags$span(class = "insileco-app-name", app_name)
  )
}

# A brand icon: "analysis", "people", "data", or "ecology", in one colour for
# light mode and one for dark mode ("dark", "lime", "green", "blue", or
# "white"). Defaults: dark on light backgrounds, lime on dark-800.
insileco_icon <- function(motif, light = "dark", dark = "lime", alt = motif) {
  src <- function(colour) {
    sprintf("insileco/icons/icon-%s-%s.svg", motif, colour)
  }
  tagList(
    tags$img(
      class = "insileco-icon insileco-on-light",
      src = src(light),
      alt = alt
    ),
    tags$img(
      class = "insileco-icon insileco-on-dark",
      src = src(dark),
      alt = alt
    )
  )
}

# The stylesheet, as an HTML dependency so that it loads after bslib's
# Bootstrap and its rules win.
insileco_css <- function() {
  htmltools::htmlDependency(
    "insileco",
    "0.1.0",
    src = c(href = "insileco"),
    stylesheet = "insileco-shiny.css"
  )
}

#' Start function
#'
#' @description Run once when the application starts: sets up logging and
#' reads the disclaimer, kept in memory for all sessions.
#'
#' @export
fct_start <- function() {
  setup_logging()

  # read the disclaimer once, before the first session needs it
  get_disclaimer(refresh = TRUE)

  app_log("INFO", "app", "Started (config: {config_name()})")
  onStop(clean_up_app)
}

clean_up_app <- function() {
  app_log("INFO", "app", "Stopped", session = NULL)
}

# Name of the active golem config (see get_golem_config()).
config_name <- function() {
  Sys.getenv("GOLEM_CONFIG_ACTIVE", Sys.getenv("R_CONFIG_ACTIVE", "default"))
}

# Package-level cache for content read once per app (see get_disclaimer()).
# The binding is locked once the package is loaded, but its content is not,
# so values can be stored in it at run time without `<<-`.
app_cache <- new.env(parent = emptyenv())

# Disclaimer shown at start up: a list with `title` and `agree` (from the
# front matter of static_docs/disclaimer.md) and `html` (its body as HTML).
# Read from the file on first use, then from the cache.
get_disclaimer <- function(refresh = FALSE) {
  if (refresh || is.null(app_cache$disclaimer)) {
    disc <- app_sys("app", "www", "static_docs", "disclaimer.md") |>
      read_md_doc()
    app_cache$disclaimer <- list(
      title = disc$front_matter$title %||% "Disclaimer",
      agree = disc$front_matter$agree %||% "I have read the disclaimer.",
      html = markdown(paste(disc$body, collapse = "\n"))
    )
  }
  app_cache$disclaimer
}

# Default map view and request area, from the golem config (`map_bbox`).
default_bbox <- function() {
  bbox <- get_golem_config("map_bbox")
  stopifnot(
    "`map_bbox` is missing from golem-config.yml" = !is.null(bbox),
    all(c("lng1", "lat1", "lng2", "lat2") %in% names(bbox))
  )
  bbox
}

# Limit of the golem config called `name` (a whole number, 1 or more);
# `default` when it is not set.
config_limit <- function(name, default) {
  value <- get_golem_config(name) %||% default
  if (
    !is.numeric(value) ||
      length(value) != 1 ||
      is.na(value) ||
      value < 1 ||
      value %% 1 != 0
  ) {
    stop(
      glue::glue("`{name}` in golem-config.yml must be a whole number, 1 or more."),
      call. = FALSE
    )
  }
  as.integer(value)
}

# Default date of the request, from the golem config (`default_date`).
default_date <- function() {
  as.Date(get_golem_config("default_date") %||% (Sys.Date() - 1))
}

# Markdown file split into its YAML front matter (a list) and its body (lines).
read_md_doc <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  delim <- which(trimws(lines) == "---")
  if (length(delim) < 2 || delim[1] != 1) {
    return(list(front_matter = list(), body = lines))
  }
  list(
    front_matter = yaml::yaml.load(
      paste(lines[(delim[1] + 1):(delim[2] - 1)], collapse = "\n")
    ),
    body = lines[-seq_len(delim[2])]
  )
}

#' Add help text.
#'
#' @param x help message (see [shiny::helpText()]).
#'
#' @return A shiny.tag object.
#'
#' @noRd
myhelptxt <- function(x) {
  helpText(
    HTML(
      glue::glue(
        '<i class="fas fa-info-circle" aria-hidden="true"></i> {htmltools::htmlEscape(x)}'
      )
    )
  )
}

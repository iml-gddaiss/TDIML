#' Logging
#'
#' @description All log messages go through `app_log()`, so they share one
#' format:
#'
#' `LEVEL [scope] [session] message`
#'
#' - `scope`: the part of the app the message is about, in lower case (`app`,
#' `session`, `disclaimer`, `map`, `data`);
#' - `session`: the first 8 characters of the Shiny session token, when the
#' message is logged within a session, so that concurrent sessions can be told
#' apart;
#' - `message`: what happened, in the past tense ("Rendered report1 to html,
#' pdf in 5.2 s"), or, for the start of a step whose outcome is logged later,
#' in the -ing form ("Rendering report1"); with the values that help
#' investigate (names, counts, durations); no trailing period. Messages are
#' kept on one line.
#'
#' Messages have no timestamp: the server that runs the app (Shiny Server,
#' Posit Connect) adds one. They are written to the standard error stream.
#' The level threshold is set by `log_level` in `golem-config.yml`.
#'
#' @noRd

# logger namespace of the app's messages
log_namespace <- function() "gulfwatch"

# Configure logger for the app: format, output, and threshold.
setup_logging <- function(level = get_golem_config("log_level") %||% "INFO") {
  ns <- log_namespace()
  logger::log_threshold(level, namespace = ns)
  # messages are formatted by app_log(), so the values they contain are never
  # interpreted again by logger
  logger::log_formatter(logger::formatter_paste, namespace = ns)
  logger::log_layout(
    logger::layout_glue_generator(format = "{level} {msg}"),
    namespace = ns
  )
  logger::log_appender(logger::appender_stderr, namespace = ns)
  invisible(level)
}

# Log a message. `msg` is a glue template evaluated in the caller's
# environment, e.g. app_log("INFO", "map", "Location {loc} not found").
app_log <- function(
  level,
  scope,
  msg,
  session = getDefaultReactiveDomain(),
  .envir = parent.frame()
) {
  msg <- glue::glue(msg, .envir = .envir) |>
    # one line per message: drop colour codes and join multi-line values
    # (e.g. error messages)
    gsub(pattern = "\033\\[[0-9;]*m", replacement = "") |>
    gsub(pattern = "\\s*\n\\s*", replacement = " ") |>
    trimws()
  sid <- if (!is.null(session) && !is.null(session$token)) {
    sprintf(" [%s]", substr(session$token, 1, 8))
  } else {
    ""
  }
  logger::log_level(
    level,
    sprintf("[%s]%s %s", scope, sid, msg),
    namespace = log_namespace()
  )
}

# Elapsed time since `start`, in seconds, rounded to 0.1 s.
elapsed_secs <- function(start) {
  round(as.numeric(difftime(Sys.time(), start, units = "secs")), 1)
}

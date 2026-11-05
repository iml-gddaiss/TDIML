#' Check that the ERDDAP server is up
#'
#' Asks the server for its version, a request small enough to answer at once.
#' Used to minitor once a week whether the server is up.
#'
#' @param timeout Seconds to wait for an answer.
#'
#' @return `TRUE` if the server answered, `FALSE` otherwise, invisibly. A
#'   message says which.
#' @export
#' @examples
#' \dontrun{
#' glf_ping()
#' }
glf_ping <- function(timeout = 12) {
  url <- paste0(sub("/?$", "/", glf_server()), "version")
  handle <- curl::new_handle(timeout = timeout, nobody = TRUE)
  status <- tryCatch(
    curl::curl_fetch_memory(url, handle = handle)$status_code,
    error = function(e) conditionMessage(e)
  )
  up <- identical(status, 200L)
  if (up) {
    cli::cli_inform("{.url {glf_server()}} is up.")
  } else {
    cli::cli_inform(c(
      "x" = "{.url {glf_server()}} is not responding.",
      "i" = if (is.numeric(status)) "HTTP status {status}." else status
    ))
  }
  invisible(up)
}

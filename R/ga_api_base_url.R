#' Base URL of the GlobalArchive API
#'
#' The address every `ga_api_*` function sends its requests to. It is defined once, here, so a
#' change of address is a change to one line.
#'
#' The default is GlobalArchive itself. To use another instance (for example a test server), set
#' the option `CheckEM.ga_api_base_url` before calling a `ga_api_*` function:
#' `options(CheckEM.ga_api_base_url = "https://example.org/api/data/")`.
#'
#' @return A character string: the base URL, ending in a slash.
#'
#' @keywords internal
#' @noRd
ga_api_base_url <- function() {
  url <- getOption("CheckEM.ga_api_base_url", default = "https://globalarchive.org/api/data/")

  # Tolerate an option set without the trailing slash
  if (!endsWith(url, "/")) {
    url <- paste0(url, "/")
  }

  url
}

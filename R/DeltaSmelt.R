#' @title Delta Smelt Shiny App
#'
#' @import shiny rmarkdown shinyjs utils
#' @return Open shiny Delta Smelt interface.
#' @name DeltaSmelt
#' @examples
#' library(utils)
#' DeltaSmelt()
#'
#' @export
library(utils)
DeltaSmelt <- function(url = "https://felipecarrillo.shinyapps.io/Smelt/") {
  if (!is.character(url) || length(url) != 1) {
    stop("Please provide a single valid URL as a character string.")
  }
  utils::browseURL(url)
}

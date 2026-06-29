#' Adds the content of assets/mapsf.gui/ to mapsf.gui/ prefix
#'
#' @noRd
.onLoad <- function(...) {
  shiny::addResourcePath(
    "mapsf.gui",
    system.file("assets/mapsf.gui", package = "mapsf.gui")
  )
}

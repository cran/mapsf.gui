# Map callout type to phosphor icon name
icon_map <- list(
  primary = "info",
  info = "info",
  success = "check-circle",
  warning = "warning",
  danger = "x-circle",
  tip = "lightbulb",
  note = "pencil-simple",
  secondary = "chat"
)

#' Callout box
#' @param type Callout type: "primary", "secondary", "info", "success", "warning", "danger", "tip", "note"
#' @param title Optional title for the callout
#' @param ... Content of the callout (e.g. paragraphs, lists, etc.)
#' @return A \code{shiny::tags$div} with the callout content
#' @examples
#' callout("warning", "Attention", tags$p("This parameter is required."))
#' callout("success", "Success", tags$p("Export completed successfully."))
#' callout("tip", "Tip", tags$p("You can double-click to zoom."))
#' @noRd
callout <- function(type = "info", title = NULL, ...) {
  header <- if (!is.null(title)) {
    shiny::tags$div(
      class = "callout-title",
      if (!is.null(icon_map[[type]])) {
        phosphoricons::ph(icon_map[[type]], class = "callout-icon")
      },
      title
    )
  }
  return(
    shiny::tags$div(
      class = paste("callout", paste0("callout-", type)),
      header,
      ...
    )
  )
}

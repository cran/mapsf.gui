#' Collapsible info callout: trigger button
#'
#' A (i) button to be placed anywhre in the UI.
#' Should be associated to a \code{callout_info_block()} sharing the same `id`.
#'
#' @param id HTML id shared with \code{callout_info_block()}.
#' @return A \code{shiny::tags$button}.
#' @noRd
callout_info_trigger <- function(id, i18n) {
  trigger_id <- paste0(id, "-trigger")

  js_open <- sprintf(
    "document.getElementById('%s').style.display = 'block';
     document.getElementById('%s').style.display = 'none';",
    id,
    trigger_id
  )

  shiny::tags$button(
    id = trigger_id,
    class = "callout-info-trigger",
    type = "button",
    title = "Info",
    onclick = js_open,
    phosphoricons::ph(
      "info",
      class = "callout-info-trigger-icon",
      title = i18n$t("Click to view detailed information")
    ),
  )
}

#' Collapsible info callout: callout block
#'
#' Hidden callout block by default, toggled by the \code{callout_info_trigger()}
#' sharing the same `id`.
#'
#' @param id HTML id shared with \code{callout_info_trigger()}.
#' @param title Optional title displayed in the callout header.
#' @param ... Content of the callout (e.g., \code{shiny::tags$p()}, lists, ...)
#' @return A \code{shiny::tags$div} (hidden by default).
#' @noRd
callout_info_block <- function(id, title = NULL, ...) {
  trigger_id <- paste0(id, "-trigger")

  js_close <- sprintf(
    "document.getElementById('%s').style.display = 'none';
     document.getElementById('%s').style.display = 'inline-flex';",
    id,
    trigger_id
  )

  header <- shiny::tags$div(
    class = "callout-title",
    phosphoricons::ph("info", class = "callout-icon", title = NULL),
    if (!is.null(title)) shiny::tags$span(title),
    shiny::tags$button(
      class = "callout-info-close",
      type = "button",
      title = "Fermer",
      onclick = js_close,
      phosphoricons::ph("x", weight = "bold")
    )
  )

  shiny::tags$div(
    id = id,
    class = "callout callout-info callout-info-collapsible",
    style = "display: none;",
    header,
    ...
  )
}

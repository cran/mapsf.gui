# Module for reusable panel UI component.
# The panel is used to display various parameter UIs for map editing (except from layers,
# which have their own panels).

# The panel takes a registry of UI/server functions for each "mode" (e.g. "export", "map_elements", etc),
# and renders the appropriate UI + runs the server.
# It exposes a reactive for the close button, and a reactive for the payload returned by the server
# of the current mode.

#' Parameter panel UI module
#' @param id Module namespace id.
#' @return A \code{shiny::tagList} to embed in any Shiny UI.
#' @noRd
param_panel_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("panel"))
}

#' Parameter panel server module
#' @param id Module namespace id. Must match the id used in \code{param_panel_ui()}.
#' @param visible_r Reactive returning TRUE when the panel should be shown.
#' @param mode_r Reactive returning the current mode (string) to determine which UI/server to run.
#' @param registry A named list of mode -> list(ui = f(ns, i18n), server = f(id, parent_ns, state, prefill_trigger, ...)).
#'  Each ui/server function pair defines the UI and server logic for a specific mode of the panel.
#' @return A list with one element:
#'   \describe{
#'     \item{close}{A reactive that becomes TRUE when the close button is clicked.}
#'   }
#' @noRd
param_panel_server <- function(id, visible_r, mode_r, registry, i18n) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    content_ns <- shiny::NS(ns("content"))

    # Track which modes have already had their server initialized
    initialized_modes <- character(0)

    # Panel UI
    output$panel <- shiny::renderUI({
      if (!isTRUE(visible_r())) {
        return(NULL)
      }
      mode <- mode_r()
      if (is.null(mode) || !mode %in% names(registry)) {
        return(NULL)
      }

      shiny::tags$div(
        class = "mapsf-gui-param-panel mapsf-gui-sidebar",
        shiny::tags$div(
          class = "d-flex justify-content-between align-items-center p-3 border-bottom",
          shiny::tags$div(
            shiny::tags$span(
              i18n$t(registry[[mode]]$title %||% mode),
              class = "title"
            ),
            registry[[mode]]$info_trigger %||% NULL,
          ),
          shiny::actionButton(
            ns("close"),
            i18n$t("Close"),
            class = "btn btn-sm btn-outline-secondary"
          )
        ),
        shiny::tags$div(
          class = "p-3",
          registry[[mode]]$ui(content_ns, i18n) # specific UI for the mode
        )
      )
    })

    # Run server of the selected mode - only once per mode
    shiny::observeEvent(
      mode_r(),
      {
        mode <- mode_r()
        if (is.null(mode) || !mode %in% names(registry)) {
          return()
        }
        if (mode %in% initialized_modes) {
          return()
        }
        registry[[mode]]$server(id = "content", parent_ns = ns)
        initialized_modes <<- c(initialized_modes, mode)
      },
      ignoreInit = TRUE
    )

    return(
      list(
        close = shiny::reactive(input$close)
      )
    )
  })
}

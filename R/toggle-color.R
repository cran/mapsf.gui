# Module for reusable toggle + color picker.
# UI: toggle_color_ui(id, label, default_color, direction)
# Server: toggle_color_server(id) -> list(value = reactive, set_color = function)

toggle_color_dep <- function() {
  return(
    htmltools::htmlDependency(
      name = "toggle-color",
      version = "1.0.0",
      package = "mapsf.gui",
      src = c(file = "assets/mapsf.gui/css"),
      stylesheet = "toggle-color.css"
    )
  )
}

#' Toggle color UI module
#'
#' Renders a labelled Apple-style on/off toggle. When on, a \code{colourpicker::colourInput}
#' is revealed and the reactive value returned by \code{toggle_color_server()}
#' reflects the chosen color. When off, the reactive value is \code{NULL}.
#'
#' @param id Module namespace id.
#' @param label Text label displayed to the left of the toggle.
#' @param default_color Default colour shown in the picker (hex string).
#' @param direction Direction the color picker expands: "down" or "up".
#' @return A \code{shiny::tagList} to embed in any Shiny UI.
#' @noRd
toggle_color_ui <- function(
  id,
  label,
  default_color = "#333333",
  direction = "down"
) {
  ns <- shiny::NS(id)

  shiny::tagList(
    toggle_color_dep(),
    # Row: label on the left, toggle switch on the right
    shiny::tags$div(
      class = "toggle-color-row",
      shiny::tags$span(class = "toggle-color-label", label),
      shiny::tags$div(
        style = "display: none;",
        shiny::checkboxInput(ns("enabled"), label = NULL, value = FALSE)
      ),
      shiny::tags$label(
        class = "toggle-switch",
        `for` = ns("enabled"),
        shiny::tags$span(class = "toggle-slider")
      )
    ),
    # color picker revealed only when the toggle is on
    shinyjs::hidden(
      shiny::tags$div(
        id = ns("color_container"),
        class = sprintf(
          "toggle-color-picker toggle-color-picker--direction-%s",
          direction
        ),
        colourpicker::colourInput(
          inputId = ns("color"),
          label = NULL,
          value = default_color,
          allowTransparent = TRUE
        )
      )
    )
  )
}

#' Toggle color server module
#'
#' @param id Module namespace id. Must match the id used in \code{toggle_color_ui()}.
#'
#' @return A list with two elements:
#'   \describe{
#'     \item{value}{A reactive returning NULL (off) or a hex colour string (on).}
#'     \item{set_color}{A function: pass a hex string to enable the toggle with
#'       that colour, or NULL to disable it. Safe to call during prefill without
#'       triggering intermediate values.}
#'   }
#' @noRd
toggle_color_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    # Holds the target color during a programmatic update.
    # Non-NULL means we are in the middle of a set_color() call and value()
    # should return this instead of input$color to avoid intermediate emissions.
    target <- shiny::reactiveVal(NULL)

    # Show/hide the colour picker when the user toggles the switch
    shiny::observeEvent(
      input$enabled,
      {
        if (isTRUE(input$enabled)) {
          shinyjs::show("color_container")
        } else {
          shinyjs::hide("color_container")
        }
      },
      ignoreInit = TRUE
    )

    # Clear the target once input$color has caught up with the expected value
    shiny::observeEvent(input$color, {
      tgt <- target()
      if (!is.null(tgt) && identical(input$color, tgt)) {
        target(NULL)
      }
    })

    value <- shiny::reactive({
      if (!isTRUE(input$enabled)) {
        return(NULL)
      }
      tgt <- target()
      if (!is.null(tgt)) {
        return(tgt)
      }
      input$color
    })

    # Programmatically set toggle state: NULL -> off, hex string -> on + set color
    set_color <- function(color) {
      if (is.null(color)) {
        target(NULL)
        shiny::updateCheckboxInput(session, "enabled", value = FALSE)
        shinyjs::hide("color_container")
      } else {
        target(color)
        colourpicker::updateColourInput(session, "color", value = color)
        shiny::updateCheckboxInput(session, "enabled", value = TRUE)
        shinyjs::show("color_container")
      }
    }

    list(value = value, set_color = set_color)
  })
}

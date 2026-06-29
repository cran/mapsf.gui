description_arrow <- function(i18n) {
  return(shiny::markdown(i18n$t(
    "The north arrow can be added with **mf_arrow()** and customized in its position (`pos` argument), color (`col` argument) and size (`cex` argument).\n\nOther options (not available in the GUI) are `adj` (to adjust the postion of the north arrow in x and y directions) and `align` (which accepts an object of class `sf` or `sfc` to adjust the arrow to the real north).\n\n<a href='https://riatelab.github.io/mapsf/reference/mf_arrow.html' target='_blank'>&#x2197; Reference documentation</a>"
  )))
}

arrow_initial_pos_choices <- c(
  "topleft",
  "top",
  "topright",
  "right",
  "bottomright",
  "bottom",
  "bottomleft",
  "left",
  "interactive"
)

panel_arrow_ui <- function(ns, i18n) {
  return(
    shiny::tagList(
      shiny::tags$div(
        callout_info_block("arrow-info", "mf_arrow", description_arrow(i18n)),
        shiny::checkboxInput(
          ns("use_arrow"),
          i18n$t("Add north arrow"),
          value = FALSE
        ),
        shiny::conditionalPanel(
          condition = paste0("input['", ns("use_arrow"), "'] == true"),
          shiny::selectInput(
            ns('arrow_pos'),
            bslib::tooltip(
              i18n$t('Position'),
              shiny::span(id = ns("arrow_pos_tooltip"), shiny::tags$b("pos"))
            ),
            choices = arrow_initial_pos_choices,
            selected = NULL,
            selectize = FALSE
          ),
          toggle_color_ui(
            ns("arrow_col"),
            bslib::tooltip(
              i18n$t("Custom color"),
              shiny::span(id = ns("arrow_col_tooltip"), shiny::tags$b("col"))
            ),
            direction = "up"
          ),
          customNumericInput(
            ns("arrow_cex"),
            bslib::tooltip(
              i18n$t("Size"),
              shiny::span(id = ns("arrow_cex_tooltip"), shiny::tags$b("cex"))
            ),
            value = 1,
            min = 0.1,
            max = 5,
            step = 0.1
          )
        )
      )
    )
  )
}

panel_arrow_server <- function(
  id,
  parent_ns,
  state,
  prefill_trigger = shiny::reactive(0),
  map_click,
  i18n
) {
  return(
    shiny::moduleServer(id, function(input, output, session) {
      # Color toggle sub-modules
      arrow_col_mod <- toggle_color_server("arrow_col")

      update_pos_tooltip <- function(value, delay = 0) {
        is_default <- value == arg_default(mapsf::mf_arrow, "pos")
        tv <- make_content_tooltip(value, is_default, quote = TRUE)
        update_tooltip(session$ns, "arrow", "pos", tv, delay)
      }

      update_cex_tooltip <- function(value, delay = 0) {
        if (is.na(value)) {
          update_tooltip(session$ns, "arrow", "cex", NULL, delay)
          return()
        }
        is_default <- value == arg_default(mapsf::mf_arrow, "cex")
        tv <- make_content_tooltip(value, is_default)
        update_tooltip(session$ns, "arrow", "cex", tv, delay)
      }

      update_col_tooltip <- function(value, delay = 0) {
        is_default <- is.null(value)
        tv <- if (is_default) {
          get_theme_value(state$theme$x, "highlight")
        } else {
          value
        }
        tv <- make_content_tooltip(tv, is_default, quote = TRUE)
        update_tooltip(session$ns, "arrow", "col", tv, delay)
      }

      # Prefill with current state when panel is opened
      shiny::observeEvent(prefill_trigger(), {
        shiny::updateCheckboxInput(
          session,
          "use_arrow",
          value = isTRUE(state$map_elements$arrow$use)
        )

        # set_color() sets prefill_color reactiveVal before enabling the toggle,
        # so renderUI always creates colourInput with the correct colour directly.
        arrow_col_mod$set_color(state$map_elements$arrow$col)

        # Update position choices based on current state (to keep "interactive" if previously selected)
        arrow_pos_choices <- if (
          isTRUE(state$map_elements$arrow$use) &&
            startsWith(state$map_elements$arrow$pos %||% "", "c(")
        ) {
          c(arrow_initial_pos_choices, state$map_elements$arrow$pos)
        } else {
          arrow_initial_pos_choices
        }

        shiny::updateSelectInput(
          session,
          "arrow_pos",
          choices = arrow_pos_choices,
          selected = if (isTRUE(state$map_elements$arrow$use)) {
            state$map_elements$arrow$pos
          } else {
            arg_default(mapsf::mf_arrow, "pos")
          }
        )

        shiny::updateNumericInput(
          session,
          "arrow_cex",
          value = state$map_elements$arrow$cex %||%
            arg_default(mapsf::mf_arrow, "cex")
        )

        update_pos_tooltip(
          state$map_elements$arrow$pos %||% arg_default(mapsf::mf_arrow, "pos"),
          delay = 20
        )
        update_cex_tooltip(
          state$map_elements$arrow$cex %||% arg_default(mapsf::mf_arrow, "cex"),
          delay = 20
        )
        update_col_tooltip(state$map_elements$arrow$col, delay = 20)
      })

      shiny::observeEvent(input$use_arrow, {
        state$map_elements$arrow$use <- input$use_arrow
      })

      # If the user selects an interactive position,
      # we need to capture the click on the map to get the coordinates
      shiny::observeEvent(input$arrow_pos, {
        if (input$arrow_pos == "interactive") {
          shinyjs::runjs(
            "document.getElementById('main').classList.add('cursor-crosshair');"
          )
          bslib::show_toast(
            toast = bslib::toast(
              i18n$t(
                "Please click on the map to set the position of the north arrow."
              ),
              duration_s = NA,
              id = "notification-arrow",
              type = "info",
              position = "top-center"
            )
          )
          click <- shiny::reactiveVal(NULL)
          click_observer <- shiny::observeEvent(
            map_click(),
            {
              bslib::hide_toast(id = "notification-arrow")
              shinyjs::runjs(
                "document.getElementById('main').classList.remove('cursor-crosshair');"
              )
              coords <- get_coords_in_map_units(map_click(), state)
              click(round(coords, 4))
            },
            ignoreInit = TRUE
          )
          shiny::observeEvent(
            click(),
            {
              if (!is.null(click())) {
                coords <- click()
                new_choice <- paste0("c(", coords[1], ", ", coords[2], ")")
                update_choices <- c(arrow_initial_pos_choices, new_choice)
                shiny::updateSelectInput(
                  session,
                  "arrow_pos",
                  choices = update_choices,
                  selected = new_choice
                )
                click_observer$destroy()
              }
            },
            ignoreInit = TRUE
          )
        }
        # Update state
        state$map_elements$arrow$pos <- input$arrow_pos
        # Update corresponding tooltip
        update_pos_tooltip(state$map_elements$arrow$pos)
      })

      shiny::observeEvent(input$arrow_cex, {
        state$map_elements$arrow$cex <- input$arrow_cex
        update_cex_tooltip(state$map_elements$arrow$cex)
      })

      shiny::observeEvent(
        arrow_col_mod$value(),
        {
          state$map_elements$arrow$col <- arrow_col_mod$value()
          update_col_tooltip(state$map_elements$arrow$col)
        },
        ignoreNULL = FALSE
      )

      return(list())
    })
  )
}

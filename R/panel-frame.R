description_frame <- function(i18n) {
  return(shiny::markdown(i18n$t(
    "A frame can be added with **mf_frame()** and customized in its extent (`extent` argument, which accepts either `map` or `figure`), color (`col` argument), line width (`lwd` argument) and line type (`lty` argument).\n\nNote that some themes already declare a frame (this is the case, for example, with the `rzine` theme). In this case, using **mf_frame()** will override the default theme frame with the specified options.\n\n<a href='https://riatelab.github.io/mapsf/reference/mf_frame.html' target='_blank'>&#x2197; Reference documentation</a>"
  )))
}

panel_frame_ui <- function(ns, i18n) {
  return(
    shiny::tagList(
      shiny::tags$div(
        callout_info_block("frame-info", "mf_frame", description_frame(i18n)),
        shiny::checkboxInput(
          ns("use_frame"),
          i18n$t("Add frame"),
          value = FALSE
        ),
        shiny::conditionalPanel(
          condition = paste0("input['", ns("use_frame"), "'] == true"),
          shiny::selectInput(
            ns('frame_extent'),
            bslib::tooltip(
              i18n$t('Extent'),
              shiny::span(
                id = ns("frame_extent_tooltip"),
                shiny::tags$b("extent")
              )
            ),
            choices = c("map", "figure"),
            selected = arg_default(mapsf::mf_frame, "extent"),
            selectize = FALSE
          ),
          toggle_color_ui(
            ns("frame_col"),
            bslib::tooltip(
              i18n$t("Custom color"),
              shiny::span(id = ns("frame_col_tooltip"), shiny::tags$b("col"))
            ),
            direction = "up"
          ),
          customNumericInput(
            ns("frame_lwd"),
            bslib::tooltip(
              i18n$t("Line width"),
              shiny::span(id = ns("frame_lwd_tooltip"), shiny::tags$b("lwd"))
            ),
            value = arg_default(mapsf::mf_frame, "lwd"),
            min = 0.1,
            max = 5,
            step = 0.1
          ),
          shiny::selectInput(
            ns('frame_lty'),
            bslib::tooltip(
              i18n$t('Line type'),
              shiny::span(id = ns("frame_lty_tooltip"), shiny::tags$b("lty"))
            ),
            choices = prepare_lty_types(i18n),
            selected = arg_default(mapsf::mf_frame, "lty"),
            selectize = FALSE
          )
        )
      )
    )
  )
}

panel_frame_server <- function(
  id,
  parent_ns,
  state,
  prefill_trigger = shiny::reactive(0),
  map_click,
  i18n
) {
  return(
    shiny::moduleServer(id, function(input, output, session) {
      frame_col_mod <- toggle_color_server("frame_col")

      update_extent_tooltip <- function(value, delay = 0) {
        is_default <- value == arg_default(mapsf::mf_frame, "extent")
        tv <- make_content_tooltip(value, is_default, quote = TRUE)
        update_tooltip(session$ns, "frame", "extent", tv, delay)
      }

      update_col_tooltip <- function(value, delay = 0) {
        is_default <- is.null(value)
        tv <- if (is_default) {
          get_theme_value(state$theme$x, "highlight")
        } else {
          value
        }
        tv <- make_content_tooltip(tv, is_default, quote = TRUE)
        update_tooltip(session$ns, "frame", "col", tv, delay)
      }

      update_lwd_tooltip <- function(value, delay = 0) {
        if (is.na(value)) {
          update_tooltip(session$ns, "frame", "lwd", NULL, delay)
          return()
        }
        is_default <- value == arg_default(mapsf::mf_frame, "lwd")
        tv <- make_content_tooltip(value, is_default)
        update_tooltip(session$ns, "frame", "lwd", tv, delay)
      }

      update_lty_tooltip <- function(value, delay = 0) {
        is_default <- value == arg_default(mapsf::mf_frame, "lty")
        tv <- make_content_tooltip(value, is_default)
        update_tooltip(session$ns, "frame", "lty", tv, delay)
      }

      shiny::observeEvent(prefill_trigger(), {
        vextent <- state$map_elements$frame$extent %||%
          arg_default(mapsf::mf_frame, "extent")
        vlwd <- state$map_elements$frame$lwd %||%
          arg_default(mapsf::mf_frame, "lwd")
        vlty <- state$map_elements$frame$lty %||%
          arg_default(mapsf::mf_frame, "lty")

        shiny::updateCheckboxInput(
          session,
          "use_frame",
          value = isTRUE(state$map_elements$frame$use)
        )
        shiny::updateSelectInput(session, "frame_extent", selected = vextent)
        shiny::updateNumericInput(session, "frame_lwd", value = vlwd)
        shiny::updateSelectInput(session, "frame_lty", selected = vlty)
        frame_col_mod$set_color(state$map_elements$frame$col)

        update_extent_tooltip(vextent, delay = 20)
        update_lwd_tooltip(vlwd, delay = 20)
        update_lty_tooltip(vlty, delay = 20)
        update_col_tooltip(state$map_elements$frame$col, delay = 20)
      })

      shiny::observeEvent(input$use_frame, {
        state$map_elements$frame$use <- input$use_frame
      })

      shiny::observeEvent(input$frame_extent, {
        state$map_elements$frame$extent <- input$frame_extent
        update_extent_tooltip(state$map_elements$frame$extent)
      })

      shiny::observeEvent(
        frame_col_mod$value(),
        {
          state$map_elements$frame$col <- frame_col_mod$value()
          update_col_tooltip(state$map_elements$frame$col)
        },
        ignoreNULL = FALSE
      )

      shiny::observeEvent(input$frame_lwd, {
        state$map_elements$frame$lwd <- as.numeric(input$frame_lwd)
        update_lwd_tooltip(state$map_elements$frame$lwd)
      })

      shiny::observeEvent(input$frame_lty, {
        state$map_elements$frame$lty <- as.numeric(input$frame_lty)
        update_lty_tooltip(state$map_elements$frame$lty)
      })
    })
  )
}

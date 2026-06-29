description_dimensions <- function(i18n) {
  return(shiny::markdown(i18n$t(
    "Dimensions and resolution are crucial parameters for map export, as they directly impact the quality of the exported map and the height/width ratio of the resulting image. Those values are used by both **mf_svg()** and **mf_png()** functions for export.\n\n<a href='https://riatelab.github.io/mapsf/articles/how_to_export_maps.html' target='_blank'>&#x2197; Vignette about exporting maps</a>"
  )))
}

panel_dimensions_ui <- function(ns, i18n) {
  shiny::tagList(
    callout_info_block(
      "dimensions-info",
      i18n$t("Dimensions"),
      description_dimensions(i18n)
    ),
    shiny::tags$div(
      class = "mb-4",
      shiny::selectInput(
        ns("dimension_mode"),
        bslib::tooltip(
          i18n$t('Dimension mode'),
          shiny::span(id = ns("export_dimension_mode_tooltip"))
        ),
        choices = prepare_dimension_mode_choices(i18n),
        selected = "define_width",
        width = "100%",
        selectize = FALSE
      ),
      shiny::conditionalPanel(
        condition = sprintf(
          "input['%s'] != 'define_height'",
          ns("dimension_mode")
        ),
        customNumericInput(
          ns('export_width'),
          bslib::tooltip(
            i18n$t('Width (px)'),
            shiny::span(id = ns("export_width_tooltip"), shiny::tags$b("width"))
          ),
          value = 920,
          min = 10,
          max = 4000,
          step = 1,
          width = "100%"
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf(
          "input['%s'] != 'define_width'",
          ns("dimension_mode")
        ),
        customNumericInput(
          ns('export_height'),
          bslib::tooltip(
            i18n$t('Height (px)'),
            shiny::span(
              id = ns("export_height_tooltip"),
              shiny::tags$b("height")
            )
          ),
          value = 700,
          min = 10,
          max = 4000,
          step = 1,
          width = "100%"
        )
      )
    ),
    shiny::tags$div(
      class = "mb-4",
      shiny::tags$h4(i18n$t('Resolution')),
      customNumericInput(
        ns('export_res'),
        bslib::tooltip(
          i18n$t('Resolution (ppi, pixels per inch)'),
          shiny::span(
            id = ns("export_res_tooltip"),
            shiny::tags$b("resolution")
          )
        ),
        value = 96,
        min = 10,
        max = 300,
        step = 1,
        width = "100%"
      )
    ),
    shiny::tags$div(
      class = "mb-4",
      shiny::tags$h4(i18n$t("Map extent")),
      bslib::tooltip(
        shiny::tags$span(i18n$t(
          "Expand the map extent (share of the current extent)"
        )),
        shiny::span(
          id = ns("export_expandBB_tooltip"),
          shiny::tags$b("expandBB")
        )
      ),
      shiny::tags$div(
        class = "d-flex flex-column align-items-center expandbb-inputs mt-3",
        shiny::tags$div(
          class = "d-flex gap-2",
          customNumericInput(
            ns("expandBB_top"),
            NULL,
            value = 0,
            step = 0.05,
            max = 1,
            min = -1,
            width = "100px"
          ),
        ),
        shiny::tags$div(
          class = "d-flex gap-2",
          customNumericInput(
            ns("expandBB_left"),
            NULL,
            value = 0,
            step = 0.05,
            max = 1,
            min = -1,
            width = "100px"
          ),
          customNumericInput(
            ns("expandBB_right"),
            NULL,
            value = 0,
            step = 0.05,
            max = 1,
            min = -1,
            width = "100px"
          )
        ),
        shiny::tags$div(
          class = "d-flex gap-2",
          customNumericInput(
            ns("expandBB_bottom"),
            NULL,
            value = 0,
            step = 0.05,
            max = 1,
            min = -1,
            width = "100px"
          ),
        )
      )
    )
  )
}

updateThemeInput <- function(session, inputId, value) {
  session$sendInputMessage(inputId, list(value = value))
}

panel_dimensions_server <- function(
  id,
  parent_ns,
  state,
  prefill_trigger = shiny::reactive(0),
  i18n
) {
  shiny::moduleServer(id, function(input, output, session) {
    update_width_tooltip <- function(value, delay = 0) {
      tv <- make_content_tooltip(value)
      update_tooltip(session$ns, "export", "width", tv, delay)
    }

    update_height_tooltip <- function(value, delay = 0) {
      tv <- make_content_tooltip(value)
      update_tooltip(session$ns, "export", "height", tv, delay)
    }

    update_res_tooltip <- function(value, delay = 0) {
      tv <- make_content_tooltip(value)
      update_tooltip(session$ns, "export", "res", tv, delay)
    }

    update_expandBB_tooltip <- function(value, delay = 0) {
      is_default = value == "c(0, 0, 0, 0)"
      tv <- make_content_tooltip(value, is_default)
      update_tooltip(session$ns, "export", "expandBB", tv, delay)
    }

    update_dimension_mode_tooltip <- function(value, delay = 0) {
      value_display <- switch(
        value,
        "define_width" = i18n$t(
          "Use only the <b>width</b> argument on mf_png/mf_svg, <b>height</b> is computed to get an optimal map ratio"
        ),
        "define_height" = i18n$t(
          "Use only the <b>height</b> argument on mf_png/mf_svg, <b>width</b> is computed to get an optimal map ratio"
        ),
        "define_both" = i18n$t(
          "Use both <b>width</b> and <b>height</b> arguments on mf_png/mf_svg to get a custom map ratio"
        )
      )
      value_display <- gsub("'", "\\\\'", value_display) # Because we may have "'" in translation
      shinyjs::runjs(sprintf(
        "setTimeout(() => { document.getElementById('%s').innerHTML = '%s'; }, %d)",
        session$ns("export_dimension_mode_tooltip"),
        value_display,
        delay
      ))
    }

    shiny::observeEvent(
      prefill_trigger(),
      {
        shiny::updateSelectInput(
          session = session,
          inputId = "dimension_mode",
          selected = state$export$strategy
        )
        if (!is.null(state$export$width)) {
          shiny::updateNumericInput(
            session,
            "export_width",
            value = state$export$width
          )
        }
        if (!is.null(state$export$height)) {
          shiny::updateNumericInput(
            session,
            "export_height",
            value = state$export$height
          )
        }
        shiny::updateNumericInput(
          session,
          "expandBB_top",
          value = state$export$expandBB[3]
        )
        shiny::updateNumericInput(
          session,
          "expandBB_left",
          value = state$export$expandBB[2]
        )
        shiny::updateNumericInput(
          session,
          "expandBB_right",
          value = state$export$expandBB[4]
        )
        shiny::updateNumericInput(
          session,
          "expandBB_bottom",
          value = state$export$expandBB[1]
        )
        shiny::updateNumericInput(
          session,
          "export_res",
          value = state$export$res
        )

        update_dimension_mode_tooltip(state$export$strategy, delay = 20)
        update_width_tooltip(state$export$width, delay = 20)
        update_height_tooltip(state$export$height, delay = 20)
        update_res_tooltip(state$export$res, delay = 20)
        update_expandBB_tooltip(
          paste0("c(", paste(state$export$expandBB, collapse = ", "), ")"),
          delay = 20
        )
      },
      ignoreInit = FALSE
    )

    shiny::observeEvent(input$dimension_mode, {
      if (input$dimension_mode == "define_width") {
        state$export$strategy <- "define_width"
        state$export$width <- if (!is.null(state$export$width)) {
          state$export$width
        } else {
          compute_dimension(state, "width")
        }
        state$export$height <- NULL
        shiny::updateNumericInput(
          session,
          "export_width",
          value = state$export$width
        )
      } else if (input$dimension_mode == "define_height") {
        state$export$strategy <- "define_height"
        state$export$height <- if (!is.null(state$export$height)) {
          state$export$height
        } else {
          compute_dimension(state, "height")
        }
        state$export$width <- NULL
        shiny::updateNumericInput(
          session,
          "export_height",
          value = state$export$height
        )
      } else {
        state$export$strategy <- "define_both"
        state$export$width <- if (!is.null(state$export$width)) {
          state$export$width
        } else {
          compute_dimension(state, "width")
        }
        state$export$height <- if (!is.null(state$export$height)) {
          state$export$height
        } else {
          compute_dimension(state, "height")
        }
        shiny::updateNumericInput(
          session,
          "export_width",
          value = state$export$width
        )
        shiny::updateNumericInput(
          session,
          "export_height",
          value = state$export$height
        )
      }

      update_dimension_mode_tooltip(state$export$strategy)
      update_width_tooltip(state$export$width)
      update_height_tooltip(state$export$height)
    })

    shiny::observeEvent(input$export_width, {
      if (
        state$export$strategy == "define_width" ||
          state$export$strategy == "define_both"
      ) {
        state$export$width <- input$export_width
      }
      update_width_tooltip(state$export$width)
    })

    shiny::observeEvent(input$export_height, {
      if (
        state$export$strategy == "define_height" ||
          state$export$strategy == "define_both"
      ) {
        state$export$height <- input$export_height
      }
      update_height_tooltip(state$export$height)
    })

    shiny::observeEvent(input$expandBB_top, {
      state$export$expandBB[3] <- input$expandBB_top
    })

    shiny::observeEvent(input$expandBB_left, {
      state$export$expandBB[2] <- input$expandBB_left
    })

    shiny::observeEvent(input$expandBB_right, {
      state$export$expandBB[4] <- input$expandBB_right
    })

    shiny::observeEvent(input$expandBB_bottom, {
      state$export$expandBB[1] <- input$expandBB_bottom
    })

    shiny::observeEvent(input$export_res, {
      state$export$res <- input$export_res
      update_res_tooltip(state$export$res)
    })

    return(list())
  })
}

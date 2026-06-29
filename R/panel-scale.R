description_scale <- function(i18n) {
  return(shiny::markdown(i18n$t(
    "The scale bar can be added with **mf_scale()** and customized in its position (`pos` argument), color (`col` argument), text size (`cex` argument) and line width (`lwd` argument).\n\nOther options (not available in the GUI) are `adj` (to adjust the postion of the scale bar in x and y directions) and `x` (which accepts an object of class `crs`, `sf` or `sfc`; if set, the CRS of `x` will be used instead of `crs_units` to define CRS units.).\n\n<a href='https://riatelab.github.io/mapsf/reference/mf_scale.html' target='_blank'>&#x2197; Reference documentation</a>"
  )))
}

scale_initial_pos_choices <- c("bottomright", "bottomleft", "interactive")

panel_scale_ui <- function(ns, i18n) {
  return(
    shiny::tagList(
      shiny::tags$div(
        callout_info_block("scale-info", "mf_scale", description_scale(i18n)),
        bslib::tooltip(
          shiny::checkboxInput(
            ns("use_scale"),
            i18n$t("Add scale bar"),
            value = FALSE
          ),
          shiny::uiOutput(ns("scale_bar_tooltip"), inline = TRUE),
        ),
        shiny::conditionalPanel(
          condition = paste0("input['", ns("use_scale"), "'] == true"),
          shiny::selectInput(
            ns('scale_pos'),
            bslib::tooltip(
              i18n$t('Position'),
              shiny::span(id = ns("scale_pos_tooltip"), shiny::tags$b("pos"))
            ),
            choices = scale_initial_pos_choices,
            selected = NULL,
            selectize = FALSE
          ),
          toggle_color_ui(
            ns("scale_col"),
            bslib::tooltip(
              i18n$t("Custom color"),
              shiny::span(id = ns("scale_col_tooltip"), shiny::tags$b("col"))
            ),
            direction = "up"
          ),
          shiny::tags$div(
            # Grouping text size and line width inputs and stacking them horizontally
            # (and left aligning them) to save vertical space in the panel)
            class = "d-flex gap-4 align-items-center",
            customNumericInput(
              ns("scale_cex"),
              bslib::tooltip(
                i18n$t("Text size"),
                shiny::span(id = ns("scale_cex_tooltip"), shiny::tags$b("cex"))
              ),
              value = 0.6,
              min = 0.1,
              max = 5,
              step = 0.1,
              width = "11em"
            ),
            customNumericInput(
              ns("scale_lwd"),
              bslib::tooltip(
                i18n$t("Line width"),
                shiny::span(id = ns("scale_lwd_tooltip"), shiny::tags$b("lwd"))
              ),
              value = 1,
              min = 0.1,
              max = 5,
              step = 0.1,
              width = "11em"
            )
          ),
          shiny::selectInput(
            ns("scale_units"),
            bslib::tooltip(
              i18n$t("Scale unit"),
              shiny::span(
                id = ns("scale_scale_units_tooltip"),
                shiny::tags$b("scale_units")
              )
            ),
            c("km", "m", "mi", "ft"),
            selected = "km",
            selectize = FALSE
          )
        )
      )
    )
  )
}

panel_scale_server <- function(
  id,
  parent_ns,
  state,
  prefill_trigger = shiny::reactive(0),
  data_list_rv,
  map_click,
  i18n
) {
  return(
    shiny::moduleServer(id, function(input, output, session) {
      # Color toggle sub-modules
      scale_col_mod <- toggle_color_server("scale_col")

      # Tooltip update functions
      update_pos_tooltip <- function(value, delay = 0) {
        is_default <- value == arg_default(mapsf::mf_scale, "pos")
        tv <- make_content_tooltip(value, is_default, quote = TRUE)
        update_tooltip(session$ns, "scale", "pos", tv, delay)
      }

      update_cex_tooltip <- function(value, delay = 0) {
        if (is.na(value)) {
          update_tooltip(session$ns, "scale", "cex", NULL, delay)
          return()
        }
        is_default <- value == arg_default(mapsf::mf_scale, "cex")
        tv <- make_content_tooltip(value, is_default)
        update_tooltip(session$ns, "scale", "cex", tv, delay)
      }

      update_lwd_tooltip <- function(value, delay = 0) {
        if (is.na(value)) {
          update_tooltip(session$ns, "scale", "lwd", NULL, delay)
          return()
        }
        is_default <- value == arg_default(mapsf::mf_scale, "lwd")
        tv <- make_content_tooltip(value, is_default)
        update_tooltip(session$ns, "scale", "lwd", tv, delay)
      }

      update_col_tooltip <- function(value, delay = 0) {
        is_default <- is.null(value)
        tv <- if (is_default) {
          get_theme_value(state$theme$x, "highlight")
        } else {
          value
        }
        tv <- make_content_tooltip(tv, is_default, quote = TRUE)
        update_tooltip(session$ns, "scale", "col", tv, delay)
      }

      update_scale_units_tooltip <- function(value, delay = 0) {
        is_default <- value == arg_default(mapsf::mf_scale, "scale_units")
        tv <- make_content_tooltip(value, is_default, quote = TRUE)
        update_tooltip(session$ns, "scale", "scale_units", tv)
      }

      # Determine if any layer has longlat CRS to conditionally
      # allow interactive positioning (which requires map units in degrees)
      has_longlat_layer <- shiny::reactive({
        dl <- data_list_rv()
        if (length(dl) == 0) {
          return(FALSE)
        }

        any(vapply(
          dl,
          function(l) {
            return(isTRUE(sf::st_is_longlat(l)))
          },
          logical(1)
        ))
      })

      # Disable scale bar options if there's a longlat layer,
      # and uncheck the "Add scale bar" option if the user
      # tries to enable it in that case
      shiny::observe({
        is_longlat <- has_longlat_layer()
        shinyjs::toggleState("use_scale", condition = !is_longlat)
        output$scale_bar_tooltip <- shiny::renderUI({
          if (is_longlat) {
            return(
              i18n$t(
                "Scale bar is not available for geographic (lon/lat) CRS layers."
              )
            )
          }
          return(
            i18n$t(
              "Note that scale bar is only available for non-geographic layers."
            )
          )
        })
        if (is_longlat && isTRUE(input$use_scale)) {
          shiny::updateCheckboxInput(session, "use_scale", value = FALSE)
          state$map_elements$scale$use <- FALSE
        }
      })

      # Prefill with current state when panel is opened
      shiny::observeEvent(prefill_trigger(), {
        shiny::updateCheckboxInput(
          session,
          "use_scale",
          value = isTRUE(state$map_elements$scale$use)
        )

        # set_color() sets prefill_color reactiveVal before enabling the toggle,
        # so renderUI always creates colourInput with the correct colour directly.
        scale_col_mod$set_color(state$map_elements$scale$col)

        # Update position choices based on current state (to keep "interactive" if previously selected)
        scale_pos_choices <- if (
          isTRUE(state$map_elements$scale$use) &&
            startsWith(state$map_elements$scale$pos %||% "", "c(")
        ) {
          c(scale_initial_pos_choices, state$map_elements$scale$pos)
        } else {
          scale_initial_pos_choices
        }

        vpos <- if (isTRUE(state$map_elements$scale$use)) {
          state$map_elements$scale$pos
        } else {
          arg_default(mapsf::mf_scale, "pos")
        }
        vcex <- state$map_elements$scale$cex %||%
          arg_default(mapsf::mf_scale, "cex")
        vlwd <- state$map_elements$scale$lwd %||%
          arg_default(mapsf::mf_scale, "lwd")
        vscaleunits <- state$map_elements$scale$scale_units %||%
          arg_default(mapsf::mf_scale, "scale_units")

        shiny::updateSelectInput(
          session,
          "scale_pos",
          choices = scale_pos_choices,
          selected = vpos
        )
        shiny::updateNumericInput(session, "scale_cex", value = vcex)
        shiny::updateNumericInput(session, "scale_lwd", value = vlwd)
        shiny::updateSelectInput(session, "scale_units", selected = vscaleunits)

        update_pos_tooltip(vpos, delay = 20)
        update_cex_tooltip(vcex, delay = 20)
        update_lwd_tooltip(vlwd, delay = 20)
        update_scale_units_tooltip(vscaleunits, delay = 20)
        update_col_tooltip(state$map_elements$scale$col, delay = 20)
      })

      shiny::observeEvent(input$use_scale, {
        state$map_elements$scale$use <- input$use_scale
      })

      # If the user selects an interactive position,
      # we need to capture the click on the map to get the coordinates
      shiny::observeEvent(input$scale_pos, {
        if (input$scale_pos == "interactive") {
          shinyjs::runjs(
            "document.getElementById('main').classList.add('cursor-crosshair');"
          )
          bslib::show_toast(
            toast = bslib::toast(
              i18n$t(
                "Please click on the map to set the position of the scale bar."
              ),
              duration_s = NA,
              id = "notification-scale",
              type = "info",
              position = "top-center"
            )
          )
          click <- shiny::reactiveVal(NULL)
          click_observer <- shiny::observeEvent(
            map_click(),
            {
              bslib::hide_toast(id = "notification-scale")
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
                update_choices <- c(scale_initial_pos_choices, new_choice)
                shiny::updateSelectInput(
                  session,
                  "scale_pos",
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
        state$map_elements$scale$pos <- input$scale_pos
        # Update corresponding tooltip
        update_pos_tooltip(state$map_elements$scale$pos)
      })

      shiny::observeEvent(input$scale_cex, {
        state$map_elements$scale$cex <- input$scale_cex
        update_cex_tooltip(state$map_elements$scale$cex)
      })

      shiny::observeEvent(input$scale_lwd, {
        state$map_elements$scale$lwd <- input$scale_lwd
        update_lwd_tooltip(state$map_elements$scale$lwd)
      })

      shiny::observeEvent(
        scale_col_mod$value(),
        {
          state$map_elements$scale$col <- scale_col_mod$value()
          update_col_tooltip(state$map_elements$scale$col)
        },
        ignoreNULL = FALSE
      )

      shiny::observeEvent(input$scale_units, {
        state$map_elements$scale$scale_units <- input$scale_units
        update_scale_units_tooltip(state$map_elements$scale$scale_units)
      })

      return(list())
    })
  )
}

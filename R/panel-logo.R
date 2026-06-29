description_logo <- function(i18n) {
  return(shiny::markdown(i18n$t(
    "Logos/images can be added with **mf_logo()** and customized in their position (`pos` argument) and size (`cex` argument).\n\nThe other options (not available in the GUI) is `adj` (to adjust the postion of the logo in x and y directions).\n\n<a href='https://riatelab.github.io/mapsf/reference/mf_logo.html' target='_blank'>&#x2197; Reference documentation</a>"
  )))
}

logo_initial_pos_choices <- c(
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

panel_logo_ui <- function(ns, i18n) {
  return(
    shiny::tagList(
      shiny::tags$div(
        callout_info_block("logo-info", "mf_logo", description_logo(i18n)),
        shiny::checkboxInput(ns("use_logo"), i18n$t("Add logo"), value = FALSE),
        shiny::conditionalPanel(
          condition = paste0("input['", ns("use_logo"), "'] == true"),
          shiny::fileInput(
            ns("logo_file"),
            bslib::tooltip(
              i18n$t("Select an image file to use as a logo on the map."),
              shiny::span(
                id = ns("logo_filename_tooltip"),
                shiny::tags$b("filename")
              )
            ),
            accept = c("image/png", "image/jpeg")
          ),
          shiny::uiOutput(ns("logo_preview"), class = "form-group"),
          # TODO: display the following only after there is a logo imported
          shiny::selectInput(
            ns('logo_pos'),
            bslib::tooltip(
              i18n$t('Position'),
              shiny::span(id = ns("logo_pos_tooltip"), shiny::tags$b("pos"))
            ),
            choices = logo_initial_pos_choices,
            selected = NULL,
            selectize = FALSE
          ),
          shiny::checkboxInput(
            ns("logo_not_resize"),
            bslib::tooltip(
              i18n$t("Use image initial size"),
              shiny::span(
                id = ns("logo_resize_tooltip"),
                shiny::tags$b("resize")
              )
            ),
            value = FALSE
          ),
          customNumericInput(
            ns("logo_cex"),
            bslib::tooltip(
              i18n$t("Scaling factor"),
              shiny::span(id = ns("logo_cex_tooltip"), shiny::tags$b("cex"))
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

panel_logo_server <- function(
  id,
  parent_ns,
  state,
  prefill_trigger = shiny::reactive(0),
  map_click,
  i18n
) {
  return(
    shiny::moduleServer(id, function(input, output, session) {
      update_filename_tooltip <- function(value, delay = 0) {
        if (is.null(value) || value == "") {
          return()
        }
        tv <- make_content_tooltip(value, quote = TRUE)
        update_tooltip(session$ns, "logo", "filename", tv, delay)
      }

      update_pos_tooltip <- function(value, delay = 0) {
        if (is.null(value)) {
          return()
        }
        is_default <- value == arg_default(mapsf::mf_logo, "pos")
        tv <- make_content_tooltip(value, is_default, quote = TRUE)
        update_tooltip(session$ns, "logo", "pos", tv, delay)
      }

      update_resize_tooltip <- function(value, delay = 0) {
        if (is.null(value)) {
          return()
        }
        is_default <- value == arg_default(mapsf::mf_logo, "resize")
        tv <- make_content_tooltip(value, is_default)
        update_tooltip(session$ns, "logo", "resize", tv)
      }

      update_cex_tooltip <- function(value, delay = 0) {
        if (is.null(value) || is.na(value)) {
          update_tooltip(session$ns, "logo", "cex", NULL, delay)
          return()
        }
        is_default <- value == arg_default(mapsf::mf_logo, "cex")
        tv <- make_content_tooltip(value, is_default)
        update_tooltip(session$ns, "logo", "cex", tv)
      }

      updateLogoPreview <- function() {
        if (is.null(input$logo_file)) {
          output$logo_preview <- shiny::renderUI({
            return(NULL)
          })
        } else {
          # Store the selected logo in the environment to be used in the main server when rendering the map
          output$logo_preview <- shiny::renderUI({
            b64img <- base64enc::base64encode(input$logo_file$datapath)
            img <- paste0("data:", input$logo_file$type, ";base64,", b64img)
            return(
              shiny::tags$div(
                shiny::tags$strong(i18n$t("Selected logo:")),
                shiny::tags$br(),
                shiny::tags$img(
                  src = img,
                  style = "max-width: 200px; height: auto;"
                )
              )
            )
          })
        }
      }

      # Prefill with current state when panel is opened
      shiny::observeEvent(
        prefill_trigger(),
        {
          shiny::updateCheckboxInput(
            session,
            "use_logo",
            value = isTRUE(state$map_elements$logo$use)
          )

          # Update position choices based on current state (to keep "interactive" if previously selected)
          # TODO: fix init of "pos" with default mf_logo "pos" value
          logo_pos_choices <- if (
            isTRUE(state$map_elements$logo$use) &&
              startsWith(state$map_elements$logo$pos %||% "", "c(")
          ) {
            c(logo_initial_pos_choices, state$map_elements$logo$pos)
          } else {
            logo_initial_pos_choices
          }
          shiny::updateSelectInput(
            session,
            "logo_pos",
            choices = logo_pos_choices,
            selected = state$map_elements$logo$pos
          )
          shiny::updateCheckboxInput(
            session,
            "logo_not_resize",
            value = isFALSE(state$map_elements$logo$resize)
          )
          shinyjs::runjs(
            if (isFALSE(state$map_elements$logo$resize)) {
              "if (document.getElementById('param-content-logo_cex')?.parentElement) { document.getElementById('param-content-logo_cex').parentElement.style.display = 'none'; }"
            } else {
              "if (document.getElementById('param-content-logo_cex')?.parentElement) { document.getElementById('param-content-logo_cex').parentElement.style.display = 'block'; }"
            }
          )
          shiny::updateNumericInput(
            session,
            "logo_cex",
            value = state$map_elements$logo$cex
          )

          update_filename_tooltip(
            state$map_elements$logo$filename %||% "",
            delay = 20
          )
          update_pos_tooltip(state$map_elements$logo$pos, delay = 20)
          update_resize_tooltip(state$map_elements$logo$resize, delay = 20)
          update_cex_tooltip(state$map_elements$logo$cex, delay = 20)
        },
        ignoreInit = FALSE
      )

      shiny::observeEvent(input$use_logo, {
        state$map_elements$logo$use <- input$use_logo
      })

      shiny::observeEvent(input$logo_file, {
        # Update state
        shiny::req(input$logo_file)
        state$map_elements$logo$filepath <- input$logo_file$datapath
        state$map_elements$logo$filename <- input$logo_file$name
        # Update preview in the UI
        updateLogoPreview()
        # Update corresponding tooltip
        update_filename_tooltip(state$map_elements$logo$filename)
      })

      shiny::observeEvent(input$logo_pos, {
        if (input$logo_pos == "interactive") {
          shinyjs::runjs(
            "document.getElementById('main').classList.add('cursor-crosshair');"
          )
          bslib::show_toast(
            toast = bslib::toast(
              i18n$t(
                "Please click on the map to set the position of the logo."
              ),
              duration_s = NA,
              id = "notification-logo",
              type = "info",
              position = "top-center"
            )
          )
          click <- shiny::reactiveVal(NULL)
          click_observer <- shiny::observeEvent(
            map_click(),
            {
              bslib::hide_toast(id = "notification-logo")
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
                update_choices <- c(logo_initial_pos_choices, new_choice)
                shiny::updateSelectInput(
                  session,
                  "logo_pos",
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
        state$map_elements$logo$pos <- input$logo_pos
        # Update corresponding tooltip
        update_pos_tooltip(state$map_elements$logo$pos)
      })

      shiny::observeEvent(input$logo_not_resize, {
        # Update state (note that we have a "reversed" input here (logo_not_resize)
        # and that we need to control the display of the cex option
        if (input$logo_not_resize) {
          state$map_elements$logo$resize <- FALSE
          shinyjs::runjs(
            "document.getElementById('param-content-logo_cex').parentElement.style.display = 'none';"
          )
        } else {
          state$map_elements$logo$resize <- TRUE
          shinyjs::runjs(
            "document.getElementById('param-content-logo_cex').parentElement.style.display = 'block';"
          )
        }
        # Update corresponding tooltip
        update_resize_tooltip(state$map_elements$logo$resize)
      })

      debounced_logo_cex <- shiny::debounce(
        shiny::reactive(input$logo_cex),
        500
      )

      shiny::observeEvent(debounced_logo_cex(), {
        state$map_elements$logo$cex <- debounced_logo_cex()
        update_cex_tooltip(state$map_elements$logo$cex)
      })

      return(NULL)
    })
  )
}

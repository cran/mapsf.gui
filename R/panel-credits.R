description_credits <- function(i18n) {
  return(shiny::markdown(i18n$t(
    "Credits are text elements that can be added to the map to provide information about the data sources, authorship, or any other relevant information with **mf_credits()**.\n\nThey can be positioned in the default theme position or in three different locations: bottom left, bottom right or right bottom (in which the text is rotated vertically).\n\nThe content of the credits can include line breaks using `\\n` for better formatting.\n\n<a href='https://riatelab.github.io/mapsf/reference/mf_credits.html' target='_blank'>&#x2197; Reference documentation</a>"
  )))
}

panel_credits_ui <- function(ns, i18n) {
  pos_txt <- i18n$t("Default theme position")
  choice_credits <- c("bottomleft", "bottomright", "rightbottom")

  return(
    shiny::tagList(
      shiny::tags$div(
        callout_info_block(
          "credits-info",
          "mf_credits",
          description_credits(i18n)
        ),
        shiny::textInput(
          ns("credits_txt"),
          bslib::tooltip(
            i18n$t("Content"),
            shiny::span(id = ns("credits_txt_tooltip"), shiny::tags$b("txt"))
          ),
        ),
        shiny::selectInput(
          ns('credits_pos'),
          bslib::tooltip(
            i18n$t('Position'),
            shiny::span(id = ns("credits_pos_tooltip"), shiny::tags$b("pos"))
          ),
          choices = choice_credits,
          selected = NULL,
          selectize = FALSE
        ),
        customNumericInput(
          ns("credits_cex"),
          bslib::tooltip(
            i18n$t("Text size"),
            shiny::span(id = ns("credits_cex_tooltip"), shiny::tags$b("cex"))
          ),
          value = arg_default(mapsf::mf_credits, "cex"),
          min = 0.1,
          max = 5,
          step = 0.1
        ),
        toggle_color_ui(
          ns("credits_col"),
          bslib::tooltip(
            i18n$t("Custom color"),
            shiny::span(id = ns("credits_col_tooltip"), shiny::tags$b("col"))
          ),
          direction = "up"
        )
      )
    )
  )
}

panel_credits_server <- function(
  id,
  parent_ns,
  state,
  prefill_trigger = shiny::reactive(0)
) {
  shiny::moduleServer(id, function(input, output, session) {
    # Color toggle
    credits_col_mod <- toggle_color_server("credits_col")

    update_txt_tooltip <- function(value, delay = 0) {
      txt_display <- gsub("\n", "\\\\n", value)
      tv <- make_content_tooltip(txt_display, quote = TRUE)
      update_tooltip(session$ns, "credits", "txt", tv, delay)
    }

    update_pos_tooltip <- function(value, delay = 0) {
      is_default <- value == arg_default(mapsf::mf_credits, "pos")
      tv <- make_content_tooltip(value, is_default, quote = TRUE)
      update_tooltip(session$ns, "credits", "pos", tv, delay)
    }

    update_cex_tooltip <- function(value, delay = 0) {
      if (is.na(value)) {
        update_tooltip(session$ns, "credits", "cex", NULL, delay)
        return()
      }
      is_default <- value == arg_default(mapsf::mf_credits, "cex")
      tv <- make_content_tooltip(value, is_default)
      update_tooltip(session$ns, "credits", "cex", tv, delay)
    }

    update_col_tooltip <- function(value, delay = 0) {
      is_default <- is.null(value)
      tv <- if (is_default) {
        get_theme_value(state$theme$x, "highlight")
      } else {
        value
      }
      tv <- make_content_tooltip(tv, is_default, quote = TRUE)
      update_tooltip(session$ns, "credits", "col", tv, delay)
    }

    # Prefill with current state when panel is opened
    shiny::observeEvent(
      prefill_trigger(),
      {
        vtxt <- state$credits$txt %||% ''
        vpos <- state$credits$pos %||% arg_default(mapsf::mf_credits, "pos")
        vcex <- state$credits$cex %||% arg_default(mapsf::mf_credits, "cex")

        shiny::updateTextInput(
          session,
          "credits_txt",
          value = gsub("\n", "\\\\n", vtxt)
        )
        shiny::updateSelectInput(session, "credits_pos", selected = vpos)
        shiny::updateNumericInput(session, "credits_cex", value = vcex)
        credits_col_mod$set_color(state$credits$col)

        update_txt_tooltip(vtxt, delay = 20)
        update_pos_tooltip(vpos, delay = 20)
        update_cex_tooltip(vcex, delay = 20)
        update_col_tooltip(state$credits$col, delay = 20)
      },
      ignoreInit = FALSE
    )

    shiny::observeEvent(input$credits_txt, {
      state$credits$txt <- gsub("\\\\n", "\n", input$credits_txt)
      update_txt_tooltip(state$credits$txt)
    })

    shiny::observeEvent(input$credits_pos, {
      state$credits$pos <- input$credits_pos
      update_pos_tooltip(state$credits$pos)
    })

    shiny::observeEvent(input$credits_cex, {
      state$credits$cex <- as.numeric(input$credits_cex)
      update_cex_tooltip(state$credits$cex)
    })

    shiny::observeEvent(
      credits_col_mod$value(),
      {
        state$credits$col <- credits_col_mod$value()
        update_col_tooltip(state$credits$col)
      },
      ignoreNULL = FALSE
    )

    return(list())
  })
}

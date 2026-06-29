description_title <- function(i18n) {
  return(shiny::markdown(i18n$t(
    "The title is a text element that can be added to the map to provide a title or description with **mf_title()**.\n\nIt can be positioned in the default theme position or in three different locations: left, center or right.\n\nThe content of the title can include line breaks using `\\n` for better formatting.\n\n<a href='https://riatelab.github.io/mapsf/reference/mf_title.html' target='_blank'>&#x2197; Reference documentation</a>"
  )))
}

panel_title_ui <- function(ns, i18n) {
  pos_txt <- i18n$t("Default theme position")
  choice_title <- stats::setNames(
    list("", "left", "center", "right"),
    c(pos_txt, "", "", "")
  )

  return(
    shiny::tagList(
      shiny::tags$div(
        callout_info_block("title-info", "mf_title", description_title(i18n)),
        shiny::textInput(
          ns("title_txt"),
          bslib::tooltip(
            i18n$t("Content"),
            shiny::span(id = ns("title_txt_tooltip"), shiny::tags$b("txt"))
          )
        ),
        shiny::selectInput(
          ns('title_pos'),
          bslib::tooltip(
            i18n$t("Position"),
            shiny::span(id = ns("title_pos_tooltip"), shiny::tags$b("pos"))
          ),
          choices = choice_title,
          selected = NULL,
          selectize = FALSE
        ),
        customNumericInput(
          ns("title_cex"),
          bslib::tooltip(
            i18n$t("Size"),
            shiny::span(id = ns("title_cex_tooltip"), shiny::tags$b("cex"))
          ),
          value = 1,
          min = 0.1,
          max = 5,
          step = 0.1
        ),
        toggle_color_ui(
          ns("title_fg"),
          bslib::tooltip(
            i18n$t("Custom color"),
            shiny::span(id = ns("title_fg_tooltip"), shiny::tags$b("fg"))
          ),
          direction = "up"
        ),
        shiny::checkboxInput(
          ns("title_tab"),
          bslib::tooltip(
            i18n$t("Show title in tab"),
            shiny::span(id = ns("title_tab_tooltip"), shiny::tags$b("tab"))
          ),
          value = FALSE,
          width = "100%"
        ),
        shiny::checkboxInput(
          ns("title_inner"),
          bslib::tooltip(
            i18n$t("Display title inside the plot area"),
            shiny::span(id = ns("title_inner_tooltip"), shiny::tags$b("inner"))
          ),
          value = FALSE,
          width = "100%"
        ),
        shiny::checkboxInput(
          ns("title_banner"),
          bslib::tooltip(
            i18n$t("Display title as a banner"),
            shiny::span(
              id = ns("title_banner_tooltip"),
              shiny::tags$b("banner")
            )
          ),
          value = FALSE,
          width = "100%"
        )
      )
    )
  )
}

panel_title_server <- function(
  id,
  parent_ns,
  state,
  prefill_trigger = shiny::reactive(0)
) {
  shiny::moduleServer(id, function(input, output, session) {
    # Color toggle sub-modules
    title_fg_mod <- toggle_color_server("title_fg")

    # Functions to update tooltips
    update_txt_tooltip <- function(value, delay = 0) {
      txt_display <- gsub("\n", "\\\\n", value)
      tv <- make_content_tooltip(txt_display, quote = TRUE)
      update_tooltip(session$ns, "title", "txt", tv, delay)
    }

    update_pos_tooltip <- function(value, delay = 0) {
      pos_display <- if (is.null(value) || nchar(value) == 0) {
        get_theme_value(state$theme$x, "title", "pos")
      } else {
        value
      }
      is_default <- pos_display ==
        get_theme_value(state$theme$x, "title", "pos")
      tv <- make_content_tooltip(pos_display, is_default, quote = TRUE)
      update_tooltip(session$ns, "title", "pos", tv)
    }

    update_cex_tooltip <- function(value, delay = 0) {
      if (is.na(value)) {
        update_tooltip(session$ns, "title", "cex", NULL, delay)
        return()
      }
      is_default <- value == get_theme_value(state$theme$x, "title", "cex")
      tv <- make_content_tooltip(value, is_default)
      update_tooltip(session$ns, "title", "cex", tv, delay)
    }

    update_fg_tooltip <- function(value, delay = 0) {
      is_default <- is.null(value)
      tv <- if (is_default) {
        get_theme_value(state$theme$x, "highlight")
      } else {
        value
      }
      tv <- make_content_tooltip(tv, is_default, quote = TRUE)
      update_tooltip(session$ns, "title", "fg", tv, delay)
    }

    update_tab_tooltip <- function(value, delay = 0) {
      is_default <- value == get_theme_value(state$theme$x, "title", "tab")
      tv <- make_content_tooltip(value, is_default)
      update_tooltip(session$ns, "title", "tab", tv, delay)
    }

    update_inner_tooltip <- function(value, delay = 0) {
      is_default <- value == get_theme_value(state$theme$x, "title", "inner")
      tv <- make_content_tooltip(value, is_default)
      update_tooltip(session$ns, "title", "inner", tv, delay)
    }

    update_banner_tooltip <- function(value, delay = 0) {
      is_default <- value == get_theme_value(state$theme$x, "title", "banner")
      tv <- make_content_tooltip(value, is_default)
      update_tooltip(session$ns, "title", "banner", tv, delay)
    }

    # Prefill with current state when panel is opened
    shiny::observeEvent(
      prefill_trigger(),
      {
        vtxt <- state$title$txt %||% ""
        vpos <- state$title$pos %||% ""
        vcex <- state$title$cex %||%
          get_theme_value(state$theme$x, "title", "cex")
        vtab <- state$title$tab %||%
          get_theme_value(state$theme$x, "title", "tab")
        vinner <- state$title$inner %||%
          get_theme_value(state$theme$x, "title", "inner")
        vbanner <- state$title$banner %||%
          get_theme_value(state$theme$x, "title", "banner")

        shiny::updateTextInput(
          session,
          "title_txt",
          value = gsub("\n", "\\\\n", vtxt)
        )
        shiny::updateSelectInput(session, "title_pos", selected = vpos)
        shiny::updateNumericInput(session, "title_cex", value = vcex)
        shiny::updateCheckboxInput(session, "title_tab", value = vtab)
        shiny::updateCheckboxInput(session, "title_inner", value = vinner)
        shiny::updateCheckboxInput(session, "title_banner", value = vbanner)
        title_fg_mod$set_color(state$title$fg)

        update_txt_tooltip(vtxt, delay = 20)
        update_pos_tooltip(vpos, delay = 20)
        update_cex_tooltip(vcex, delay = 20)
        update_fg_tooltip(state$title$fg, delay = 20)
        update_tab_tooltip(vtab, delay = 20)
        update_inner_tooltip(vinner, delay = 20)
        update_banner_tooltip(vbanner, delay = 20)
      },
      ignoreInit = FALSE
    )

    shiny::observeEvent(input$title_txt, {
      state$title$txt <- gsub("\\\\n", "\n", input$title_txt)
      update_txt_tooltip(state$title$txt)
    })

    shiny::observeEvent(input$title_pos, {
      state$title$pos <- input$title_pos
      update_pos_tooltip(state$title$pos)
    })

    shiny::observeEvent(input$title_cex, {
      state$title$cex <- input$title_cex
      update_cex_tooltip(state$title$cex)
    })

    shiny::observeEvent(input$title_tab, {
      state$title$tab <- input$title_tab
      update_tab_tooltip(state$title$tab)
    })

    shiny::observeEvent(input$title_inner, {
      state$title$inner <- input$title_inner
      update_inner_tooltip(state$title$inner)
    })

    shiny::observeEvent(input$title_banner, {
      state$title$banner <- input$title_banner
      update_banner_tooltip(state$title$banner)
    })

    shiny::observeEvent(
      title_fg_mod$value(),
      {
        state$title$fg <- title_fg_mod$value()
        update_fg_tooltip(state$title$fg)
      },
      ignoreNULL = FALSE
    )

    return(list())
  })
}

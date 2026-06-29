description_theme <- function(i18n) {
  return(shiny::markdown(i18n$t(
    "**mf_theme()** sets a map theme. A theme is a set of graphical parameters that are applied to maps created with mapsf.\nThese parameters are:\n\n- figure margins and frames,\n- background, foreground and highlight colors,\n- default sequential and qualitative palettes,\n- title options (position, size, banner...).\n\n<a href='https://riatelab.github.io/mapsf/reference/mf_theme.html' target='_blank'>&#x2197; Reference documentation</a>"
  )))
}

panel_theme_ui <- function(ns, i18n) {
  shiny::tagList(
    callout_info_block("theme-info", "mf_theme", description_theme(i18n)),
    shiny::tags$div(
      class = "mb-4",
      # Create a row of button, one for each theme, with background/foreground/highligth colors
      shiny::tags$div(
        id = ns("theme_x"),
        class = "theme-swatch-input d-flex justify-content-evenly flex-wrap gap-2 flex-column",
        role = "listbox",
        tabindex = "0",
        lapply(get_themes_names(), function(th) {
          cols <- theme_colors()[[th]]
          shiny::tags$div(
            class = "theme-swatch",
            role = "option",
            `data-value` = th,
            `aria-selected` = "false",
            style = paste0(
              "background: linear-gradient(to right, ",
              cols[1],
              " 0%, ",
              cols[1],
              " 33.333%, ",
              cols[2],
              " 33.333%, ",
              cols[2],
              " 66.666%, ",
              cols[3],
              " 66.666%, ",
              cols[3],
              " 100%);"
            ),
            title = th,
            shiny::tags$span(th)
          )
        })
      )
    )
  )
}

updateThemeInput <- function(session, inputId, value) {
  session$sendInputMessage(inputId, list(value = value))
}

panel_theme_server <- function(
  id,
  parent_ns,
  state,
  prefill_trigger = shiny::reactive(0),
  i18n
) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observeEvent(
      prefill_trigger(),
      {
        updateThemeInput(session, "theme_x", state$theme$x %||% "base")
      },
      ignoreInit = FALSE
    )

    shiny::observeEvent(input$theme_x, {
      state$theme$x <- input$theme_x
    })

    return(list())
  })
}

#' Header bar for mapsf.gui
#' @param i18n An i18n object for translations
#' @return A \code{shiny::tags$header}
#' @noRd
ui_header <- function(i18n) {
  return(
    shiny::tags$header(
      class = "mapsf-gui-header border-bottom",
      shiny::tags$nav(
        class = "navbar navbar-expand bg-body-tertiary", # navbar-expand -> never collapsed
        shiny::tags$div(
          class = "container-fluid",
          shiny::tags$a(
            class = "navbar-brand",
            href = "#",
            shiny::tags$img(
              src = "mapsf.gui/img/mapsf_gui_logo.png",
              alt = "mapsf.gui logo",
              width = "30",
              height = "30"
            ),
            shiny::tags$strong("mapsf.gui")
          ),
          shiny::tags$ul(
            class = "navbar-nav",
            # Code panel
            shiny::tags$li(
              class = "nav-item code-nav-item",
              shiny::tags$a(
                class = "nav-link code-nav-toggle",
                href = "#",
                id = "display_code_btn",
                role = "button",
                `aria-expanded` = "false",
                `aria-controls` = "code-panel",
                phosphoricons::ph("code", weight = "bold", size = 14),
                shiny::tags$span(class = "ms-1", i18n$t("Code")),
                shiny::tags$span(
                  class = "code-nav-caret",
                  `aria-hidden` = "true"
                )
              ),
              shiny::absolutePanel(
                class = "draggable-container",
                shiny::tags$div(
                  id = "code-panel",
                  class = "code-dropdown-panel shadow border rounded bg-body d-none",
                  `aria-labelledby` = "display_code_btn",
                  shiny::tags$div(
                    class = "d-flex align-items-center justify-content-between px-3 py-2 border-bottom",
                    shiny::tags$span(
                      class = "small fw-semibold text-muted text-uppercase",
                      i18n$t("Generated code")
                    ),
                    shiny::tags$button(
                      id = "copy_code",
                      type = "button",
                      class = "btn btn-sm btn-outline-secondary d-flex align-items-center gap-1",
                      title = i18n$t("Copy code to clipboard"),
                      style = "position: absolute; top: 40px; right: 10px;",
                      phosphoricons::ph("copy", size = 14)
                    )
                  ),
                  shiny::tags$div(
                    class = "code-dropdown-body",
                    shiny::uiOutput("code")
                  )
                ),
                draggable = TRUE
              )
            )
          )
        )
      ),
    )
  )
}

#' Footer bar for mapsf.gui
#' @param i18n An i18n object for translations
#' @return A \code{shiny::tags$footer}
#' @noRd
ui_footer <- function(i18n) {
  langs <- i18n$get_languages()
  # The current language is used to set the active class on the correct button
  current_lang <- i18n$get_key_translation()
  lang_buttons <- lapply(langs, function(l) {
    shiny::tags$button(
      type = "button",
      class = paste(
        "btn btn-sm btn-outline-primary",
        if (l == current_lang) "active" else ""
      ),
      `data-lang` = l,
      onclick = sprintf("Shiny.setInputValue('lang', '%s')", l),
      toupper(l)
    )
  })

  return(
    shiny::tags$footer(
      class = "mapsf-gui-footer footer-bar mt-auto bg-body-tertiary border-top d-flex justify-content-end align-items-center px-2",
      shiny::tags$div(
        class = "d-flex justify-content-between w-100 py-2",
        shiny::tags$div(
          class = "d-flex align-items-center gap-2",
          shiny::tags$div(
            class = "ms-auto",
            bslib::input_dark_mode(id = "color_mode", mode = "light")
          ),
          shiny::tags$div(
            class = "btn-group lang-switcher",
            role = "group",
            `aria-label` = "Language",
            lang_buttons
          ),
          shiny::tags$div(
            id = "about_info",
            style = "cursor: pointer;",
            phosphoricons::ph(
              'info',
              size = 16,
              weight = "fill",
              vertical_align = "middle",
              title = i18n$t("About")
            )
          )
        ),
        shiny::tags$div(
          shiny::tags$span(
            style = "vertical-align: sub;",
            "\ua9 mapsf.gui team, 2026"
          )
        )
      )
    )
  )
}

#' Main UI for mapsf.gui
#' @return A shiny UI
#' @noRd
ui <- function(i18n) {
  return(
    shiny::fillPage(
      title = "mapsf.gui",
      # TODO: find why the addition of shiny.i18n leads to errors in the JS console
      # when starting the app (shinyapp.ts:762 [shiny] Error in inputBinding.receiveMessage()).
      shiny.i18n::usei18n(i18n),
      shinyjs::useShinyjs(),
      html_dependency_mapsfgui(),
      html_dependency_highlightjs(),
      shiny::tags$head(
        shiny::tags$link(
          rel = "icon",
          href = "mapsf.gui/favicon.ico",
          type = "image/x-icon"
        ),
        shiny::tags$meta(name = "google", content = "notranslate")
      ),
      shiny::fluidPage(
        class = "d-flex flex-column px-0 mapsf-gui-page",
        theme = bs_theme_mapsfgui(),
        ui_header(i18n),
        shiny::tags$div(
          class = "mapsf-gui-container",
          shiny::tags$div(
            class = "mapsf-gui-body",
            shiny::tags$div(
              class = "mapsf-gui-sidebar p-3 border-end overflow-auto bg-body-tertiary",
              data_manager_ui("data", i18n),
              shiny::tags$div(
                class = "text-center mb-3",
                shiny::actionButton(
                  "open_import_modal",
                  i18n$t("Import data"),
                  class = "btn-success",
                  width = "100%"
                ),
              ),
              shiny::tags$hr(),
              layer_manager_ui("layers", i18n),
              shiny::tags$hr(),
              #shiny::h4(i18n$t("Map layout")),
              shiny::tags$div(
                class = "d-flex gap-2",
                shiny::actionButton(
                  "open_theme",
                  i18n$t("Theme"),
                  class = "btn btn-secondary w-100 mb-2"
                ),
                shiny::actionButton(
                  "open_dimensions",
                  i18n$t("Dimensions"),
                  class = "btn btn-secondary w-100 mb-2"
                )
              ),
              shiny::actionButton(
                "show_map_elements",
                i18n$t("Map elements"),
                class = "btn btn-secondary w-100 mb-2"
              ),
              shiny::conditionalPanel(
                "input.show_map_elements % 2 == 1",
                shiny::tags$div(
                  class = "map-elements-panel border p-2",
                  shiny::tags$div(
                    class = "d-flex flex-row align-items-center justify-content-center gap-2",
                    shiny::tags$div(
                      class = "d-flex align-items-baseline",
                      shiny::actionButton(
                        "open_title",
                        i18n$t("Title"),
                        class = "btn btn-outline-secondary w-90 mb-2"
                      )
                    ),
                    shiny::tags$div(
                      class = "d-flex align-items-baseline",
                      shiny::actionButton(
                        "open_credits",
                        i18n$t("Credits"),
                        class = "btn btn-outline-secondary w-90 mb-2"
                      )
                    ),
                    shiny::tags$div(
                      class = "d-flex align-items-baseline",
                      shiny::actionButton(
                        "open_arrow",
                        i18n$t("North arrow"),
                        class = "btn btn-outline-secondary w-90 mb-2"
                      )
                    )
                  ),
                  shiny::tags$div(
                    class = "d-flex flex-row align-items-center justify-content-center gap-2",
                    shiny::tags$div(
                      class = "d-flex align-items-baseline",
                      shiny::actionButton(
                        "open_scale",
                        i18n$t("Scale bar"),
                        class = "btn btn-outline-secondary w-90 mb-2"
                      )
                    ),
                    shiny::tags$div(
                      class = "d-flex align-items-baseline",
                      shiny::actionButton(
                        "open_logo",
                        i18n$t("Logo"),
                        class = "btn btn-outline-secondary w-90 mb-2"
                      )
                    ),
                    shiny::tags$div(
                      class = "d-flex align-items-baseline",
                      shiny::actionButton(
                        "open_text",
                        i18n$t("Text"),
                        class = "btn btn-outline-secondary w-90 mb-2"
                      )
                    ),
                    shiny::tags$div(
                      class = "d-flex align-items-baseline",
                      shiny::actionButton(
                        "open_frame",
                        i18n$t("Frame"),
                        class = "btn btn-outline-secondary w-90 mb-2"
                      )
                    )
                  )
                ),
              ),
              # shiny::tags$hr(),
              # shiny::h4(i18n$t("Exportation")),
              shiny::actionButton(
                "open_export",
                i18n$t("Export settings"),
                class = "btn btn-secondary w-100 mb-2"
              )
            ),
            param_panel_ui("param"),
            shiny::uiOutput("portrayal_panel"),
            shiny::tags$div(
              id = "main",
              class = "main flex-grow-1 p-3 position-relative d-flex flex-column",
              shiny::div(id = "map-scale", class = "text-muted small"),
              shiny::imageOutput(
                "map",
                width = "100%",
                height = "100%",
                click = "map_click",
                hover = shiny::hoverOpts(
                  "map_hover",
                  delay = 100,
                  delayType = "debounce"
                )
              ),
            )
          )
        ),
        ui_footer(i18n)
      )
    )
  )
}

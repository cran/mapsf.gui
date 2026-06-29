nav_item <- function(title, ...) {
  return(
    htmltools::tagList(
      shiny::tags$ul(
        class = "nav nav-tabs",
        shiny::tags$li(
          class = "nav-item",
          shiny::tags$a(
            class = "nav-link active",
            title
          )
        )
      ),
      shiny::tags$div(
        class = "tab-content border",
        htmltools::tagList(...)
      )
    )
  )
}

panel_portrayal_ui <- function(ns, i18n, layer_name) {
  return(
    shiny::tags$div(
      class = "mapsf-gui-portrayal-panel mapsf-gui-sidebar",
      shiny::tags$div(
        class = "d-flex flex-column justify-content-between p-3 border-bottom",
        style = "width: 100%;",
        shiny::tags$div(
          shiny::tags$p(
            i18n$t("Portrayal settings"),
            class = "title",
            style = "margin: 0;"
          ),
          shiny::actionButton(
            ns("close"),
            i18n$t("Close"),
            class = "btn btn-sm btn-outline-secondary"
          ),
          class = "d-flex flex-row justify-content-between",
          style = "width: 100%;"
        ),
        shiny::tags$p(
          layer_name,
          class = "title",
          style = "white-space: nowrap; text-overflow: ellipsis; overflow: hidden; margin: 0;"
        ),
      ),
      shiny::tags$div(
        class = "p-3",
        # Hidden input to track geometry type for conditional options
        # (e.g. symbol type for points)
        # + Hidden input to track if the current variable has NA values
        shiny::tags$div(
          style = "display: none;",
          shiny::selectInput(
            ns("type_geom"),
            "Geometry type",
            choices = c(
              "POINT",
              "LINESTRING",
              "POLYGON"
            )
          ),
          shiny::checkboxInput(
            ns("has_na"),
            "Variable has missing values",
            value = FALSE
          )
        ),
        # Hidden input to track the type of portrayal (base/choro/prop/typo, which
        # determines which options are relevant) , otherwise when using directly the
        # custom swatch input, we hit some issues with the prefilling logic
        # and conditional panels
        shiny::tags$div(
          style = "display: none;",
          shiny::selectInput(
            ns("type"),
            i18n$t("Portrayal type"),
            choices = c(portrayal_types, "label"),
            selected = NULL
          )
        ),
        # Custom swatch input for portrayal type (base/choro/prop/typo).
        # This is what the user interacts with (it updates the hidden input "type"
        # to trigger the logical updates)
        shiny::tags$div(
          id = ns("type_x"),
          class = "portrayal-swatch-input d-flex justify-content-evenly align-items-center flex-wrap gap-2",
          role = "listbox",
          tabindex = "0",
          lapply(
            c(portrayal_types, "label"),
            function(type) {
              return(
                shiny::tags$div(
                  class = "portrayal-swatch",
                  role = "option",
                  `data-value` = type,
                  `aria-selected` = "false",
                  style = "cursor: pointer",
                  shiny::tags$img(
                    src = paste0("mapsf.gui/img/mf_", type, ".svg"),
                    height = 30
                  ),
                  title = if (type != "label") {
                    paste0("mf_map(..., type = '", type, "')")
                  } else {
                    "mf_label()"
                  }
                )
              )
            }
          )
        ),
        shiny::tags$hr(),
        # All options in a single row: variable selector + type-specific + common
        shiny::tags$div(
          class = "row mt-2",
          # Variable selector for types with a single variable
          shiny::conditionalPanel(
            condition = sprintf(
              "input['%s'] && input['%s'] !== '' && !(['base', 'prop_choro', 'prop_typo', 'symb_choro'].includes(input['%s']))",
              ns("type"),
              ns("type"),
              ns("type")
            ),
            nav_item(
              i18n$t("Variable"),
              shiny::selectInput(
                ns("var"),
                label = NULL,
                choices = NULL,
                width = "100%",
                selectize = FALSE
              )
            )
          ),
          # Variable selector for types with two variables
          shiny::conditionalPanel(
            condition = sprintf(
              "input['%s'] && input['%s'] !== '' && ['prop_choro', 'prop_typo', 'symb_choro'].includes(input['%s'])",
              ns("type"),
              ns("type"),
              ns("type")
            ),
            nav_item(
              i18n$t("Variables"),
              shiny::selectInput(
                ns("var1"),
                i18n$t("Variable 1 (size)"),
                choices = NULL,
                width = "100%",
                selectize = FALSE
              ),
              shiny::selectInput(
                ns("var2"),
                i18n$t("Variable 2 (color)"),
                choices = NULL,
                width = "100%",
                selectize = FALSE
              )
            )
          ),
          # Type-specific options (always rendered, visibility managed by JS/conditional)
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'base'", ns("type")),
            nav_item(
              i18n$t("Portrayal"),
              options_base_ui(ns, i18n)
            )
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'choro'", ns("type")),
            nav_item(
              i18n$t("Portrayal"),
              options_choro_ui(ns, i18n)
            )
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'prop'", ns("type")),
            nav_item(
              i18n$t("Portrayal"),
              options_prop_ui(ns, i18n)
            )
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'typo'", ns("type")),
            nav_item(
              i18n$t("Portrayal"),
              options_typo_ui(ns, i18n)
            )
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'grad'", ns("type")),
            nav_item(
              i18n$t("Portrayal"),
              options_grad_ui(ns, i18n)
            )
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'symb'", ns("type")),
            nav_item(
              i18n$t("Portrayal"),
              options_symb_ui(ns, i18n)
            )
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'prop_choro'", ns("type")),
            nav_item(
              i18n$t("Portrayal"),
              options_prop_choro_ui(ns, i18n)
            )
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'prop_typo'", ns("type")),
            nav_item(
              i18n$t("Portrayal"),
              options_prop_typo_ui(ns, i18n)
            )
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'symb_choro'", ns("type")),
            nav_item(
              i18n$t("Portrayal"),
              options_symb_choro_ui(ns, i18n)
            )
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'label'", ns("type")),
            nav_item(
              i18n$t("Portrayal"),
              options_label_ui(ns, i18n)
            )
          ),
          # Type-specific legend options (always rendered, visibility managed by JS/conditional)
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'choro'", ns("type")),
            nav_item(
              i18n$t("Legend"),
              options_choro_legend_ui(ns, i18n)
            )
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'prop'", ns("type")),
            nav_item(
              i18n$t("Legend"),
              options_prop_legend_ui(ns, i18n)
            )
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'typo'", ns("type")),
            nav_item(
              i18n$t("Legend"),
              options_typo_legend_ui(ns, i18n)
            )
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'grad'", ns("type")),
            nav_item(
              i18n$t("Legend"),
              options_grad_legend_ui(ns, i18n)
            )
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'symb'", ns("type")),
            nav_item(
              i18n$t("Legend"),
              options_symb_legend_ui(ns, i18n)
            )
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'prop_choro'", ns("type")),
            nav_item(
              i18n$t("Legend"),
              options_prop_choro_legend_ui(ns, i18n)
            )
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'prop_typo'", ns("type")),
            nav_item(
              i18n$t("Legend"),
              options_prop_typo_legend_ui(ns, i18n)
            )
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'symb_choro'", ns("type")),
            nav_item(
              i18n$t("Legend"),
              options_symb_choro_legend_ui(ns, i18n)
            )
          ),
          # Other options
          shiny::conditionalPanel(
            condition = sprintf(
              "input['%s'] === 'POLYGON' && !(['prop', 'symb', 'grad', 'prop_choro', 'prop_typo', 'symb_choro', 'label'].includes(input['%s']))",
              ns("type_geom"),
              ns("type")
            ),
            nav_item(
              i18n$t("Other options"),
              shiny::checkboxInput(
                ns('shadow'),
                bslib::tooltip(
                  i18n$t('Display a shadow'),
                  shiny::span(
                    id = ns("shadow_tooltip"),
                    shiny::tags$b("mf_shadow("),
                    "...",
                    shiny::tags$b(")")
                  )
                ),
                value = FALSE,
                width = '100%'
              ),
              shiny::conditionalPanel(
                condition = sprintf("input['%s']", ns('shadow')),
                customNumericInput(
                  ns("shadow_cex"),
                  bslib::tooltip(
                    i18n$t("Shadow extent"),
                    shiny::span(
                      id = ns("shadow_cex_tooltip"),
                      shiny::tags$b("cex")
                    )
                  ),
                  value = 1,
                  min = -10,
                  max = 10,
                  step = 1,
                  width = "100%"
                ),
                toggle_color_ui(
                  ns("shadow_col"),
                  bslib::tooltip(
                    i18n$t("Custom color"),
                    shiny::span(
                      id = ns("shadow_col_tooltip"),
                      shiny::tags$b("col")
                    )
                  ),
                  direction = "up"
                ),
              )
            )
          ),
        )
      )
    )
  )
}

updatePortrayalInput <- function(session, inputId, value) {
  session$sendInputMessage(inputId, list(value = value))
}

make_legend_pos_options <- function(opts) {
  # The logic for pre-filling legend options depends on if a specific position (in coordinates)
  # was previously set by the user (e.g. via the "interactive" position choice that captures
  # map clicks for coordinates) or if a standard position was used (e.g. "topright")
  legend_new_pos_choices <- if (startsWith(opts$leg_pos %||% "", "c(")) {
    c(legend_positions, opts$leg_pos)
  } else {
    legend_positions
  }
  return(legend_new_pos_choices)
}

# Return valid variable name vectors for bivariate portrayal types.
# Returns a named list with $var1 (size / symbol variable) and $var2 (color variable).
get_vars_for_bivariate_type <- function(data_list, data_name, type) {
  if (!data_name %in% names(data_list)) {
    return(list(var1 = character(0), var2 = character(0)))
  }
  df <- sf::st_drop_geometry(data_list[[data_name]])

  if (length(names(df)) < 1) {
    return(list(var1 = character(0), var2 = character(0)))
  }

  numeric_vars <- names(df)[sapply(df, is.numeric)]
  categ_vars <- names(df)[categorical_columns(
    df,
    max_levels = 20,
    max_frac = 0.5
  )]

  if (type == "prop_choro") {
    # var1 = absolute quantitative (size), var2 = relative quantitative (color)
    return(list(var1 = numeric_vars, var2 = numeric_vars))
  } else if (type == "prop_typo") {
    # var1 = absolute quantitative (size), var2 = qualitative (color)
    return(list(var1 = numeric_vars, var2 = categ_vars))
  } else if (type == "symb_choro") {
    # var1 = qualitative (symbol), var2 = relative quantitative (color)
    return(list(var1 = categ_vars, var2 = numeric_vars))
  } else {
    return(list(var1 = character(0), var2 = character(0)))
  }
}

# Return valid variable names from a data layer for a given map type
get_vars_for_type <- function(data_list, data_name, type) {
  if (!data_name %in% names(data_list)) {
    message(
      "In get_vars_for_type, data_name isn't in data_list - This should not happen"
    )
    return(character(0))
  }
  df <- sf::st_drop_geometry(data_list[[data_name]])
  if (length(names(df)) < 1) {
    return(character(0))
  }
  if (type %in% c("choro", "prop", "grad")) {
    return(names(df)[sapply(df, is.numeric)])
  } else if (type %in% c("typo", "symb")) {
    return(names(df)[categorical_columns(df, max_levels = 20, max_frac = 0.5)])
  } else if (type == "label") {
    return(names(df))
  }
  return(character(0))
}

panel_portrayal_server <- function(
  id,
  state,
  editing_layer_r,
  data_list_rv,
  close_panel,
  prefill_trigger,
  i18n,
  map_click
) {
  shiny::moduleServer(id, function(input, output, session) {
    # Color module for shadow option
    shadow_col_mod <- toggle_color_server("shadow_col")
    # Color module for border color option
    choro_border_col_mod <- toggle_color_server("choro_border_col")
    prop_border_col_mod <- toggle_color_server("prop_border_col")
    typo_border_col_mod <- toggle_color_server("typo_border_col")
    grad_border_col_mod <- toggle_color_server("grad_border_col")
    symb_border_col_mod <- toggle_color_server("symb_border_col")
    prop_choro_border_col_mod <- toggle_color_server("prop_choro_border_col")
    prop_typo_border_col_mod <- toggle_color_server("prop_typo_border_col")
    symb_choro_border_col_mod <- toggle_color_server("symb_choro_border_col")
    # Color module for fill color option
    prop_fill_col_mod <- toggle_color_server("prop_fill_col")
    grad_fill_col_mod <- toggle_color_server("grad_fill_col")
    label_col_mod <- toggle_color_server("col_label")

    # Functions to update tooltips for inputs in this panel,
    # with current value and default value info
    update_inches_tooltip <- function(value, type, delay = 0) {
      if (is.na(value)) {
        update_tooltip_portrayal(session$ns, type, "inches", NULL, delay)
        return()
      }
      func_name <- paste0("mapsf::mf_", type)
      is_default <- value ==
        arg_default(eval(parse(text = func_name)), "inches")
      tv <- make_content_tooltip(value, is_default)
      update_tooltip_portrayal(session$ns, type, "inches", tv, delay)
    }

    update_symbol_tooltip <- function(value, type, delay = 0) {
      func_name <- paste0("mapsf::mf_", type)
      is_default <- value ==
        arg_default(eval(parse(text = func_name)), "symbol")
      tv <- make_content_tooltip(value, is_default, quote = TRUE)
      update_tooltip_portrayal(session$ns, type, "symbol", tv, delay)
    }

    update_alpha_tooltip <- function(value, type, delay = 0) {
      if (is.null(value) || is.na(value)) {
        update_tooltip_portrayal(session$ns, type, "alpha", NULL, delay)
        return()
      }
      update_tooltip_portrayal(session$ns, type, "alpha", value, delay)
    }

    update_lwd_tooltip <- function(value, type, delay = 0) {
      if (is.na(value)) {
        update_tooltip_portrayal(session$ns, type, "lwd", NULL, delay)
        return()
      }
      func_name <- paste0("mapsf::mf_", type)
      dv <- arg_default(eval(parse(text = func_name)), "lwd")
      is_default <- if (is.null(dv)) FALSE else value == dv
      tv <- make_content_tooltip(value, is_default)
      update_tooltip_portrayal(session$ns, type, "lwd", tv, delay)
    }

    update_cex_tooltip <- function(value, type, delay = 0) {
      if (is.na(value)) {
        update_tooltip_portrayal(session$ns, type, "cex", NULL, delay)
        return()
      }
      func_name <- paste0("mapsf::mf_", type)
      dv <- arg_default(eval(parse(text = func_name)), "cex")
      is_default <- if (is.null(dv)) FALSE else value == dv
      tv <- make_content_tooltip(value, is_default)
      update_tooltip_portrayal(session$ns, type, "cex", tv, delay)
    }

    update_leg_pos_tooltip <- function(value, type, delay = 0) {
      # func_name <- paste0("mapsf::mf_", type)
      # We can't use the followinf because it calls "mf_get_leg_pos()":
      # is_default <- value == arg_default(eval(parse(text = func_name)), "leg_pos")
      tv <- make_content_tooltip(value, quote = TRUE)
      update_tooltip_portrayal(session$ns, type, "leg_pos", tv, delay)
    }

    update_leg_frame_tooltip <- function(value, type, delay = 0) {
      func_name <- paste0("mapsf::mf_", type)
      dv <- arg_default(eval(parse(text = func_name)), "leg_frame")
      dv <- if (length(dv) > 1) dv[1] else dv
      is_default <- value == dv
      tv <- make_content_tooltip(value, is_default)
      update_tooltip_portrayal(session$ns, type, "leg_frame", tv, delay)
    }

    update_breaks_tooltip <- function(value, type, delay = 0) {
      func_name <- paste0("mapsf::mf_", type)
      is_default <- value ==
        arg_default(eval(parse(text = func_name)), "breaks")
      tv <- make_content_tooltip(value, is_default, quote = TRUE)
      update_tooltip_portrayal(session$ns, type, "breaks", tv, delay)
    }

    update_pal_tooltip <- function(value, type, delay = 0) {
      tv <- make_content_tooltip(value, quote = TRUE)
      update_tooltip_portrayal(session$ns, type, "pal", tv, delay)
    }

    update_nbreaks_tooltip <- function(value, type, delay = 0) {
      if (is.na(value)) {
        update_tooltip_portrayal(session$ns, type, "nbreaks", NULL, delay)
        return()
      }
      update_tooltip_portrayal(session$ns, type, "nbreaks", value, delay)
    }

    update_rev_tooltip <- function(value, type, delay = 0) {
      func_name <- paste0("mapsf::mf_", type)
      is_default <- value == arg_default(eval(parse(text = func_name)), "rev")
      tv <- make_content_tooltip(value, is_default)
      update_tooltip_portrayal(session$ns, type, "rev", tv, delay)
    }

    update_border_tooltip <- function(value, type, delay = 0) {
      func_name <- paste0("mapsf::mf_", type)
      is_default <- is.null(value)
      tv_value <- if (is_default) {
        get_theme_value(state$theme$x, "background")
      } else {
        value
      }
      tv <- make_content_tooltip(tv_value, is_default, quote = TRUE)
      update_tooltip_portrayal(session$ns, type, "border", tv, delay)
    }

    update_col_tooltip <- function(value, type, delay = 0) {
      func_name <- paste0("mapsf::mf_", type)
      is_default <- is.null(value)
      tv_value <- if (is_default) {
        get_theme_value(state$theme$x, "highlight")
      } else {
        value
      }
      tv <- make_content_tooltip(tv_value, is_default, quote = TRUE)
      update_tooltip_portrayal(session$ns, type, "col", tv, delay)
    }

    # Tooltip that applies to all types
    lapply(
      portrayal_types,
      function(tp) {
        shiny::observeEvent(input[[paste0("lwd_", tp)]], {
          update_lwd_tooltip(input[[paste0("lwd_", tp)]], tp, 0)
        })
      }
    )

    # Tooltip that applies to all types except base
    lapply(
      setdiff(portrayal_types, "base"),
      function(tp) {
        shiny::observeEvent(input[[paste0("leg_frame_", tp)]], {
          update_leg_frame_tooltip(input[[paste0("leg_frame_", tp)]], tp, 0)
        })
        shiny::observeEvent(
          get(paste0(tp, "_border_col_mod"))$value(),
          {
            update_border_tooltip(
              get(paste0(tp, "_border_col_mod"))$value(),
              tp,
              0
            )
          },
          ignoreNULL = FALSE
        )
      }
    )

    # Tooltip that applies only to base type
    lapply(
      c("base"),
      function(tp) {
        shiny::observeEvent(input$border_base, {
          update_border_tooltip(input$border_base, tp, 0)
        })
        shiny::observeEvent(input$col_base, {
          update_col_tooltip(input$col_base, tp, 0)
        })
      }
    )

    # Tooltips for types that can take a "col" option
    lapply(
      c("prop", "grad"),
      function(tp) {
        shiny::observeEvent(
          get(paste0(tp, "_fill_col_mod"))$value(),
          {
            update_col_tooltip(get(paste0(tp, "_fill_col_mod"))$value(), tp, 0)
          },
          ignoreNULL = FALSE
        )
      }
    )

    # Tooltips for types that can't take a "col" option
    lapply(
      setdiff(portrayal_types, c("prop", "grad")),
      function(tp) {
        shiny::observeEvent(
          input[[paste0("alpha_", tp)]],
          {
            update_alpha_tooltip(input[[paste0("alpha_", tp)]], tp, 0)
          },
          ignoreNULL = FALSE
        )
      }
    )

    # Tooltips for classifications stuffs
    lapply(
      c("choro", "grad", "prop_choro", "symb_choro"),
      function(tp) {
        shiny::observeEvent(input[[paste0("breaks_", tp)]], {
          update_breaks_tooltip(input[[paste0("breaks_", tp)]], tp, 0)
        })
        shiny::observeEvent(input[[paste0("k_", tp)]], {
          update_nbreaks_tooltip(input[[paste0("k_", tp)]], tp, 0)
        })
      }
    )

    # Tooltips for portrayal that use a palette
    lapply(
      c("choro", "typo", "prop_choro", "prop_typo", "symb_choro"),
      function(tp) {
        shiny::observeEvent(input[[paste0("pal_", tp)]], {
          update_pal_tooltip(input[[paste0("pal_", tp)]], tp, 0)
        })
        shiny::observeEvent(input[[paste0("rev_", tp)]], {
          update_rev_tooltip(input[[paste0("rev_", tp)]], tp, 0)
        })
      }
    )

    # Tooltips for prop stuff
    lapply(
      c("prop", "prop_choro", "prop_typo"),
      function(tp) {
        shiny::observeEvent(input[[paste0("inches_", tp)]], {
          update_inches_tooltip(input[[paste0("inches_", tp)]], tp, 0)
        })
        shiny::observeEvent(input[[paste0("type_symbol_", tp)]], {
          update_symbol_tooltip(input[[paste0("type_symbol_", tp)]], tp, 0)
        })
      }
    )

    # Tooltips for portrayal types that can use "cex" option
    lapply(
      c("base", "choro", "typo", "symb"),
      function(tp) {
        shiny::observeEvent(input[[paste0("cex_", tp)]], {
          update_cex_tooltip(input[[paste0("cex_", tp)]], tp, 0)
        })
      }
    )

    prefill_base <- function(opts = list()) {
      colourpicker::updateColourInput(
        session,
        "col_base",
        value = opts$col %||% "#CCCCCC"
      )
      update_col_tooltip(opts$col %||% "#CCCCCC", "base", 50)

      colourpicker::updateColourInput(
        session,
        "border_base",
        value = opts$border %||% "#333333"
      )
      update_border_tooltip(opts$border %||% "#333333", "base", 50)

      shiny::updateNumericInput(
        session,
        "lwd_base",
        value = opts$lwd %||% arg_default(mapsf::mf_base, "lwd")
      )
      update_lwd_tooltip(
        opts$lwd %||% arg_default(mapsf::mf_base, "lwd"),
        "base",
        50
      )

      shiny::updateSelectInput(
        session,
        "pch_base",
        choices = prepare_pch_types(i18n),
        selected = opts$pch %||% 21
      )

      shiny::updateNumericInput(
        session,
        "cex_base",
        value = opts$cex %||% 1
      )
      update_cex_tooltip(opts$cex %||% 1, "base", 50)
    }

    prefill_choro <- function(opts = list()) {
      legend_new_pos_choices <- make_legend_pos_options(opts)
      shiny::updateNumericInput(
        session,
        "alpha_choro",
        value = opts$alpha %||% 1
      )
      update_alpha_tooltip(opts$alpha %||% 1, "choro", 50)

      shiny::updateSelectInput(
        session,
        "pal_choro",
        choices = grDevices::hcl.pals("sequential"),
        selected = opts$pal %||% "Blues 3"
      )
      update_pal_tooltip(opts$pal %||% "Blues 3", "choro", 50)

      shiny::updateNumericInput(
        session,
        "lwd_choro",
        value = opts$lwd %||% arg_default(mapsf::mf_choro, "lwd")
      )
      update_lwd_tooltip(
        opts$lwd %||% arg_default(mapsf::mf_choro, "lwd"),
        "choro",
        50
      )

      shiny::updateCheckboxInput(
        session,
        "rev_choro",
        value = isTRUE(opts$rev)
      )
      update_rev_tooltip(isTRUE(opts$rev), "choro", 50)

      shiny::updateNumericInput(session, "k_choro", value = opts$k %||% 5)
      update_nbreaks_tooltip(opts$k %||% 5, "choro", 50)

      shiny::updateSelectInput(
        session,
        "breaks_choro",
        choices = classification_methods,
        selected = opts$breaks %||% "quantile"
      )
      update_breaks_tooltip(opts$breaks %||% "quantile", "choro", 50)

      shiny::updateSelectInput(
        session,
        "pch_choro",
        choices = prepare_pch_types(i18n),
        selected = opts$pch %||% 21
      )

      shiny::updateNumericInput(
        session,
        "cex_choro",
        value = opts$cex %||% 1
      )
      update_cex_tooltip(opts$cex %||% 1, "choro", 50)

      colourpicker::updateColourInput(
        session,
        "col_na_choro",
        value = opts$col_na %||% arg_default(mapsf::mf_choro, "col_na")
      )
      # TODO: update_col_na_tooltip

      shiny::updateSelectInput(
        session,
        "leg_pos_choro",
        choices = legend_new_pos_choices,
        selected = opts$leg_pos %||% "topright"
      )
      update_leg_pos_tooltip(opts$leg_pos %||% "topright", "choro", 50)

      shiny::updateTextInput(
        session,
        "leg_title_choro",
        value = gsub("\n", "\\\\n", opts$leg_title %||% "")
      )
      # TODO: update_leg_title_tooltip

      shiny::updateNumericInput(
        session,
        "leg_val_rnd_choro",
        value = opts$leg_val_rnd %||%
          arg_default(mapsf::mf_choro, "leg_val_rnd")
      )
      # TODO: update_leg_val_rnd_tooltip

      shiny::updateTextInput(
        session,
        "leg_val_dec_choro",
        value = opts$leg_val_dec %||%
          arg_default(mapsf::mf_choro, "leg_val_dec")
      )
      # TODO: update_leg_val_dec_tooltip

      shiny::updateTextInput(
        session,
        "leg_val_big_choro",
        value = opts$leg_val_big %||%
          arg_default(mapsf::mf_choro, "leg_val_big")
      )
      # TODO: update_leg_val_big_tooltip

      shiny::updateTextInput(
        session,
        "leg_no_data_choro",
        value = opts$leg_no_data %||%
          arg_default(mapsf::mf_choro, "leg_no_data")
      )
      # TODO: update_leg_no_data_tooltip

      shiny::updateCheckboxInput(
        session,
        "leg_frame_choro",
        value = opts$leg_frame %||% arg_default(mapsf::mf_choro, "leg_frame")
      )
      update_leg_frame_tooltip(
        opts$leg_frame %||% arg_default(mapsf::mf_choro, "leg_frame"),
        "choro",
        50
      )

      choro_border_col_mod$set_color(opts$border)
      update_border_tooltip(opts$border, "choro", 50)
    }

    prefill_prop <- function(opts = list()) {
      legend_new_pos_choices <- make_legend_pos_options(opts)

      shiny::updateSelectInput(
        session,
        "type_symbol_prop",
        choices = c("circle", "square"),
        selected = opts$symbol %||% arg_default(mapsf::mf_prop, "symbol")
      )
      update_symbol_tooltip(
        opts$symbol %||% arg_default(mapsf::mf_prop, "symbol"),
        "prop",
        50
      )

      shiny::updateNumericInput(
        session,
        "inches_prop",
        value = opts$inches %||% arg_default(mapsf::mf_prop, "inches")
      )
      update_inches_tooltip(
        opts$inches %||% arg_default(mapsf::mf_prop, "inches"),
        "prop",
        100
      )

      shiny::updateNumericInput(
        session,
        "lwd_prop",
        value = opts$lwd %||% arg_default(mapsf::mf_prop, "lwd")
      )
      update_lwd_tooltip(
        opts$lwd %||% arg_default(mapsf::mf_prop, "lwd"),
        "prop",
        50
      )

      shiny::updateSelectInput(
        session,
        "leg_pos_prop",
        choices = legend_new_pos_choices,
        selected = opts$leg_pos %||% "topright"
      )
      update_leg_pos_tooltip(opts$leg_pos %||% "topright", "prop", 50)

      shiny::updateTextInput(
        session,
        "leg_title_prop",
        value = gsub("\n", "\\\\n", opts$leg_title %||% "")
      )
      # TODO: update_leg_title_tooltip

      shiny::updateNumericInput(
        session,
        "leg_val_rnd_prop",
        value = opts$leg_val_rnd %||% arg_default(mapsf::mf_prop, "leg_val_rnd")
      )
      # TODO: update_leg_val_rnd_tooltip

      shiny::updateTextInput(
        session,
        "leg_val_dec_prop",
        value = opts$leg_val_dec %||% arg_default(mapsf::mf_prop, "leg_val_dec")
      )
      # TODO: update_leg_val_dec_tooltip

      shiny::updateTextInput(
        session,
        "leg_val_big_prop",
        value = opts$leg_val_big %||% arg_default(mapsf::mf_prop, "leg_val_big")
      )
      # TODO: update_leg_val_big_tooltip

      shiny::updateCheckboxInput(
        session,
        "leg_frame_prop",
        value = opts$leg_frame %||% arg_default(mapsf::mf_prop, "leg_frame")
      )
      update_leg_frame_tooltip(
        opts$leg_frame %||% arg_default(mapsf::mf_prop, "leg_frame"),
        "prop",
        50
      )

      prop_fill_col_mod$set_color(opts$col)
      update_col_tooltip(opts$col, "prop", 50)

      prop_border_col_mod$set_color(opts$border)
      update_border_tooltip(opts$border, "prop", 50)
    }

    prefill_typo <- function(opts = list()) {
      legend_new_pos_choices <- make_legend_pos_options(opts)

      shiny::updateNumericInput(
        session,
        "alpha_typo",
        value = opts$alpha %||% 1
      )
      update_alpha_tooltip(opts$alpha %||% 1, "typo", 50)

      shiny::updateNumericInput(
        session,
        "lwd_typo",
        value = opts$lwd %||% arg_default(mapsf::mf_typo, "lwd")
      )
      update_lwd_tooltip(
        opts$lwd %||% arg_default(mapsf::mf_typo, "lwd"),
        "typo",
        50
      )

      shiny::updateSelectInput(
        session,
        "pch_typo",
        choices = prepare_pch_types(i18n),
        selected = opts$pch %||% 21
      )

      shiny::updateNumericInput(
        session,
        "cex_typo",
        value = opts$cex %||% 1
      )
      update_cex_tooltip(opts$cex %||% 1, "typo", 50)

      colourpicker::updateColourInput(
        session,
        "col_na_typo",
        value = opts$col_na %||% arg_default(mapsf::mf_typo, "col_na")
      )
      # TODO: update_col_na_tooltip

      shiny::updateSelectInput(
        session,
        "pal_typo",
        choices = grDevices::hcl.pals("qualitative"),
        selected = opts$pal %||% "Dynamic"
      )
      update_pal_tooltip(opts$pal %||% "Dynamic", "typo", 50)

      shiny::updateCheckboxInput(
        session,
        "rev_typo",
        value = isTRUE(opts$rev)
      )
      update_rev_tooltip(isTRUE(opts$rev), "typo", 50)

      shiny::updateSelectInput(
        session,
        "leg_pos_typo",
        choices = legend_new_pos_choices,
        selected = opts$leg_pos %||% "topright"
      )
      update_leg_pos_tooltip(opts$leg_pos %||% "topright", "typo", 50)

      shiny::updateTextInput(
        session,
        "leg_title_typo",
        value = gsub("\n", "\\\\n", opts$leg_title %||% "")
      )
      # TODO: update_leg_title_tooltip

      shiny::updateTextInput(
        session,
        "leg_no_data_typo",
        value = opts$leg_no_data %||% arg_default(mapsf::mf_typo, "leg_no_data")
      )
      # TODO: update_leg_no_data_tooltip

      shiny::updateCheckboxInput(
        session,
        "leg_frame_typo",
        value = opts$leg_frame %||% arg_default(mapsf::mf_typo, "leg_frame")
      )
      update_leg_frame_tooltip(
        opts$leg_frame %||% arg_default(mapsf::mf_typo, "leg_frame"),
        "typo",
        50
      )

      typo_border_col_mod$set_color(opts$border)
      update_border_tooltip(opts$border, "typo", 50)
    }

    prefill_grad <- function(opts = list()) {
      legend_new_pos_choices <- make_legend_pos_options(opts)

      shiny::updateSelectInput(
        session,
        "pch_grad",
        choices = prepare_pch_types(i18n),
        selected = opts$pch %||% 21
      )
      # TODO: update_pch_tooltip

      shiny::updateNumericInput(
        session,
        "lwd_grad",
        value = opts$lwd %||% 0.7
      )
      update_lwd_tooltip(opts$lwd %||% 0.7, "grad", 50)

      shiny::updateNumericInput(session, "k_grad", value = opts$k %||% 5)
      update_nbreaks_tooltip(opts$k %||% 5, "grad", 50)

      shiny::updateSelectInput(
        session,
        "breaks_grad",
        choices = classification_methods,
        selected = opts$breaks %||% "quantile"
      )
      update_breaks_tooltip(opts$breaks %||% "quantile", "grad", 50)

      shiny::updateSelectInput(
        session,
        "leg_pos_grad",
        choices = legend_new_pos_choices,
        selected = opts$leg_pos %||% "topright"
      )
      update_leg_pos_tooltip(opts$leg_pos %||% "topright", "grad", 50)

      shiny::updateTextInput(
        session,
        "leg_title_grad",
        value = gsub("\n", "\\\\n", opts$leg_title %||% "")
      )
      # TODO: update_leg_title_tooltip

      shiny::updateNumericInput(
        session,
        "leg_val_rnd_grad",
        value = opts$leg_val_rnd %||% arg_default(mapsf::mf_grad, "leg_val_rnd")
      )
      # TODO: update_leg_val_rnd_tooltip

      shiny::updateTextInput(
        session,
        "leg_val_dec_grad",
        value = opts$leg_val_dec %||% arg_default(mapsf::mf_grad, "leg_val_dec")
      )
      # TODO: update_leg_val_dec_tooltip

      shiny::updateTextInput(
        session,
        "leg_val_big_grad",
        value = opts$leg_val_big %||% arg_default(mapsf::mf_grad, "leg_val_big")
      )
      # TODO: update_leg_val_big_tooltip

      shiny::updateCheckboxInput(
        session,
        "leg_frame_grad",
        value = opts$leg_frame %||% arg_default(mapsf::mf_grad, "leg_frame")
      )
      update_leg_frame_tooltip(
        opts$leg_frame %||% arg_default(mapsf::mf_grad, "leg_frame"),
        "grad",
        50
      )

      grad_fill_col_mod$set_color(opts$col)
      update_col_tooltip(opts$col, "grad", 50)

      grad_border_col_mod$set_color(opts$border)
      update_border_tooltip(opts$border, "grad", 50)
    }

    prefill_symb <- function(opts = list()) {
      legend_new_pos_choices <- make_legend_pos_options(opts)

      shiny::updateSelectInput(
        session,
        "pch_symb",
        choices = prepare_pch_types(i18n),
        selected = opts$pch %||% NULL
      )
      # TODO: update_pch_tooltip

      shiny::updateSelectInput(
        session,
        "pal_symb",
        choices = grDevices::hcl.pals("qualitative"),
        selected = opts$pal %||% "Dynamic"
      )
      update_pal_tooltip(opts$pal %||% "Dynamic", "symb", 50)

      shiny::updateCheckboxInput(
        session,
        "rev_symb",
        value = isTRUE(opts$rev)
      )
      update_rev_tooltip(isTRUE(opts$rev), "symb", 50)

      shiny::updateNumericInput(
        session,
        "cex_symb",
        value = opts$cex %||% arg_default(mapsf::mf_symb, "cex")
      )
      update_cex_tooltip(
        opts$cex %||% arg_default(mapsf::mf_symb, "cex"),
        "symb",
        50
      )

      shiny::updateNumericInput(
        session,
        "alpha_symb",
        value = opts$alpha %||% 1
      )
      update_alpha_tooltip(opts$alpha %||% 1, "symb", 50)

      shiny::updateNumericInput(
        session,
        "lwd_symb",
        value = opts$lwd %||% arg_default(mapsf::mf_symb, "lwd")
      )
      update_lwd_tooltip(
        opts$lwd %||% arg_default(mapsf::mf_symb, "lwd"),
        "symb",
        50
      )

      colourpicker::updateColourInput(
        session,
        "col_na_symb",
        value = opts$col_na %||% arg_default(mapsf::mf_symb, "col_na")
      )
      # TODO: update_col_na_tooltip

      shiny::updateNumericInput(
        session,
        "cex_na_symb",
        value = opts$cex_na %||% arg_default(mapsf::mf_symb, "cex_na")
      )
      # TODO: update_cex_na_tooltip

      shiny::updateSelectInput(
        session,
        "pch_na_symb",
        selected = opts$pch_na %||% 25 # TODO: should be arg_default(mapsf::mf_symb, "pch_na")
      )
      # TODO: update_pch_na_tooltip

      shiny::updateSelectInput(
        session,
        "leg_pos_symb",
        choices = legend_new_pos_choices,
        selected = opts$leg_pos %||% "topright"
      )
      update_leg_pos_tooltip(opts$leg_pos %||% "topright", "symb", 50)

      shiny::updateTextInput(
        session,
        "leg_title_symb",
        value = gsub("\n", "\\\\n", opts$leg_title %||% "")
      )
      # TODO: update_leg_title_tooltip

      shiny::updateTextInput(
        session,
        "leg_no_data_symb",
        value = opts$leg_no_data %||% arg_default(mapsf::mf_symb, "leg_no_data")
      )
      # TODO: ipdate_leg_no_data_tooltip

      shiny::updateCheckboxInput(
        session,
        "leg_frame_symb",
        value = opts$leg_frame %||% arg_default(mapsf::mf_symb, "leg_frame")
      )
      update_leg_frame_tooltip(
        opts$leg_frame %||% arg_default(mapsf::mf_symb, "leg_frame"),
        "symb",
        50
      )

      symb_border_col_mod$set_color(opts$border)
      update_border_tooltip(opts$border, "symb", 50)
    }

    prefill_prop_choro <- function(opts = list()) {
      legend_new_pos_choices <- make_legend_pos_options(opts)

      shiny::updateSelectInput(
        session,
        "type_symbol_prop_choro",
        choices = c("circle", "square"),
        selected = opts$symbol %||% arg_default(mapsf::mf_prop_choro, "symbol")
      )
      update_symbol_tooltip(
        opts$symbol %||% arg_default(mapsf::mf_prop_choro, "symbol"),
        "prop_choro",
        100
      )

      shiny::updateNumericInput(
        session,
        "inches_prop_choro",
        value = opts$inches %||% arg_default(mapsf::mf_prop_choro, "inches")
      )
      update_inches_tooltip(
        opts$inches %||% arg_default(mapsf::mf_prop_choro, "inches"),
        "prop_choro",
        100
      )

      shiny::updateNumericInput(
        session,
        "alpha_prop_choro",
        value = opts$alpha %||% 1
      )
      update_alpha_tooltip(opts$alpha %||% 1, "prop_choro", 50)

      shiny::updateNumericInput(
        session,
        "lwd_prop_choro",
        value = opts$lwd %||% arg_default(mapsf::mf_prop_choro, "lwd")
      )
      update_lwd_tooltip(
        opts$lwd %||% arg_default(mapsf::mf_prop_choro, "lwd"),
        "prop_choro",
        50
      )

      colourpicker::updateColourInput(
        session,
        "col_na_prop_choro",
        value = opts$col_na %||% arg_default(mapsf::mf_prop_choro, "col_na")
      )
      # TODO: update_col_na_tooltip

      shiny::updateSelectInput(
        session,
        "pal_prop_choro",
        choices = grDevices::hcl.pals("sequential"),
        selected = opts$pal %||% "Blues 3"
      )
      update_pal_tooltip(opts$pal %||% "Blues 3", "prop_choro", 50)

      shiny::updateCheckboxInput(
        session,
        "rev_prop_choro",
        value = isTRUE(opts$rev)
      )
      update_rev_tooltip(isTRUE(opts$rev), "prop_choro", 50)

      shiny::updateNumericInput(session, "k_prop_choro", value = opts$k %||% 5)
      update_nbreaks_tooltip(opts$k %||% 5, "prop_choro", 50)

      shiny::updateSelectInput(
        session,
        "breaks_prop_choro",
        choices = classification_methods,
        selected = opts$breaks %||% "quantile"
      )
      update_breaks_tooltip(opts$breaks %||% "quantile", "prop_choro", 50)

      shiny::updateSelectInput(
        session,
        "leg_pos_prop_choro",
        choices = legend_new_pos_choices,
        selected = opts$leg_pos %||% "topright"
      )
      update_leg_pos_tooltip(opts$leg_pos %||% "topright", "prop_choro", 50)

      shiny::updateTextInput(
        session,
        "leg_title1_prop_choro",
        value = gsub("\n", "\\\\n", opts$leg_title[1] %||% "")
      )
      # TODO: update_leg_title_tooltip

      shiny::updateTextInput(
        session,
        "leg_title2_prop_choro",
        value = gsub("\n", "\\\\n", opts$leg_title[2] %||% "")
      )
      # TODO: update_leg_title_tooltip

      shiny::updateNumericInput(
        session,
        "leg_val_rnd1_prop_choro",
        value = opts$leg_val_rnd[1] %||%
          arg_default(mapsf::mf_prop_choro, "leg_val_rnd")[1]
      )
      # TODO: update_leg_val_rnd_tooltip

      shiny::updateNumericInput(
        session,
        "leg_val_rnd2_prop_choro",
        value = opts$leg_val_rnd[2] %||%
          arg_default(mapsf::mf_prop_choro, "leg_val_rnd")[2]
      )
      # TODO: update_leg_val_rnd_tooltip

      shiny::updateTextInput(
        session,
        "leg_val_dec_prop_choro",
        value = opts$leg_val_dec %||%
          arg_default(mapsf::mf_prop_choro, "leg_val_dec")
      )
      # TODO: update_leg_val_dec_tooltip

      shiny::updateTextInput(
        session,
        "leg_val_big_prop_choro",
        value = opts$leg_val_big %||%
          arg_default(mapsf::mf_prop_choro, "leg_val_big")
      )
      # TODO: update_leg_val_big_tooltip

      shiny::updateTextInput(
        session,
        "leg_no_data_prop_choro",
        value = opts$leg_no_data %||%
          arg_default(mapsf::mf_prop_choro, "leg_no_data")
      )
      # TODO: update_leg_no_data_tooltip

      shiny::updateCheckboxInput(
        session,
        "leg_frame_prop_choro",
        value = opts$leg_frame[1] %||%
          arg_default(mapsf::mf_prop_choro, "leg_frame")[1]
      )
      update_leg_frame_tooltip(
        opts$leg_frame[1] %||%
          arg_default(mapsf::mf_prop_choro, "leg_frame")[1],
        "prop_choro",
        50
      )

      prop_choro_border_col_mod$set_color(opts$border)
      update_border_tooltip(opts$border, "prop_choro", 50)
    }

    prefill_prop_typo <- function(opts = list()) {
      legend_new_pos_choices <- make_legend_pos_options(opts)

      shiny::updateSelectInput(
        session,
        "type_symbol_prop_typo",
        choices = c("circle", "square"),
        selected = opts$symbol %||% arg_default(mapsf::mf_prop_typo, "symbol")
      )
      update_symbol_tooltip(
        opts$symbol %||% arg_default(mapsf::mf_prop_typo, "symbol"),
        "prop_typo",
        100
      )

      shiny::updateNumericInput(
        session,
        "inches_prop_typo",
        value = opts$inches %||% arg_default(mapsf::mf_prop_typo, "inches")
      )
      update_inches_tooltip(
        opts$inches %||% arg_default(mapsf::mf_prop_typo, "inches"),
        "prop_typo",
        100
      )

      shiny::updateNumericInput(
        session,
        "alpha_prop_typo",
        value = opts$alpha %||% 1
      )
      update_alpha_tooltip(opts$alpha %||% 1, "prop_typo", 50)

      shiny::updateNumericInput(
        session,
        "lwd_prop_typo",
        value = opts$lwd %||% arg_default(mapsf::mf_prop_typo, "lwd")
      )
      update_lwd_tooltip(
        opts$lwd %||% arg_default(mapsf::mf_prop_typo, "lwd"),
        "prop_typo",
        50
      )

      colourpicker::updateColourInput(
        session,
        "col_na_prop_typo",
        value = opts$col_na %||% arg_default(mapsf::mf_prop_typo, "col_na")
      )
      # TODO: update_col_na_tooltip

      shiny::updateSelectInput(
        session,
        "pal_prop_typo",
        choices = grDevices::hcl.pals("qualitative"),
        selected = opts$pal %||% "Set 2"
      )
      update_pal_tooltip(opts$pal %||% "Set 2", "prop_typo", 50)

      shiny::updateCheckboxInput(
        session,
        "rev_prop_typo",
        value = isTRUE(opts$rev)
      )
      update_rev_tooltip(isTRUE(opts$rev), "prop_typo", 50)

      shiny::updateTextInput(
        session,
        "leg_title1_prop_typo",
        value = gsub("\n", "\\\\n", opts$leg_title[1] %||% "")
      )
      # TODO: update_leg_title_tooltip

      shiny::updateTextInput(
        session,
        "leg_title2_prop_typo",
        value = gsub("\n", "\\\\n", opts$leg_title[2] %||% "")
      )
      # TODO: update_leg_title_tooltip

      shiny::updateSelectInput(
        session,
        "leg_pos_prop_typo",
        choices = legend_new_pos_choices,
        selected = opts$leg_pos %||% "topright"
      )
      update_leg_pos_tooltip(opts$leg_pos %||% "topright", "prop_typo", 50)

      shiny::updateTextInput(
        session,
        "leg_val_dec_prop_typo",
        value = opts$leg_val_dec %||%
          arg_default(mapsf::mf_prop_typo, "leg_val_dec")
      )
      # TODO: update_leg_val_dec_tooltip

      shiny::updateTextInput(
        session,
        "leg_val_big_prop_typo",
        value = opts$leg_val_big %||%
          arg_default(mapsf::mf_prop_typo, "leg_val_big")
      )
      # TODO: update_leg_val_big_tooltip

      shiny::updateTextInput(
        session,
        "leg_no_data_prop_typo",
        value = opts$leg_no_data %||%
          arg_default(mapsf::mf_prop_typo, "leg_no_data")
      )
      # TODO: update_leg_no_data_tooltip

      shiny::updateCheckboxInput(
        session,
        "leg_frame_prop_typo",
        value = opts$leg_frame[1] %||%
          arg_default(mapsf::mf_prop_typo, "leg_frame")[1]
      )
      update_leg_frame_tooltip(
        opts$leg_frame[1] %||% arg_default(mapsf::mf_prop_typo, "leg_frame")[1],
        "prop_typo",
        50
      )

      prop_typo_border_col_mod$set_color(opts$border)
      update_border_tooltip(opts$border, "prop_typo", 50)
    }

    prefill_symb_choro <- function(opts = list()) {
      legend_new_pos_choices <- make_legend_pos_options(opts)

      shiny::updateSelectInput(
        session,
        "pch_symb_choro",
        selected = opts$symbol
      )
      # TODO: update_pch_tooltip

      shiny::updateSelectInput(
        session,
        "pal_symb_choro",
        choices = grDevices::hcl.pals("sequential"),
        selected = opts$pal
      )
      update_pal_tooltip(opts$pal, "symb_choro", 50)

      shiny::updateCheckboxInput(
        session,
        "rev_symb_choro",
        value = isTRUE(opts$rev)
      )
      update_rev_tooltip(isTRUE(opts$rev), "symb_choro", 50)

      shiny::updateSelectInput(
        session,
        "breaks_symb_choro",
        choices = classification_methods,
        selected = opts$breaks %||% arg_default(mapsf::mf_symb_choro, "breaks")
      )
      update_breaks_tooltip(
        opts$breaks %||% arg_default(mapsf::mf_symb_choro, "breaks"),
        "symb_choro",
        50
      )

      shiny::updateNumericInput(
        session,
        "k_symb_choro",
        value = opts$k %||% 5
      )
      update_nbreaks_tooltip(opts$k %||% 5, "symb_choro", 50)

      shiny::updateNumericInput(
        session,
        "alpha_symb_choro",
        value = opts$alpha %||% 1
      )
      update_alpha_tooltip(opts$alpha %||% 1, "symb_choro", 50)

      shiny::updateNumericInput(
        session,
        "lwd_symb_choro",
        value = opts$lwd %||% arg_default(mapsf::mf_symb_choro, "lwd")
      )
      update_lwd_tooltip(
        opts$lwd %||% arg_default(mapsf::mf_symb_choro, "lwd"),
        "symb_choro",
        50
      )

      shiny::updateSelectInput(
        session,
        "leg_pos_symb_choro",
        choices = legend_new_pos_choices,
        selected = opts$leg_pos %||% "topright"
      )
      update_leg_pos_tooltip(opts$leg_pos %||% "topright", "symb_choro", 50)

      shiny::updateTextInput(
        session,
        "leg_title1_symb_choro",
        value = gsub("\n", "\\\\n", opts$leg_title[1] %||% "")
      )
      # TODO: update_leg_title_tooltip

      shiny::updateTextInput(
        session,
        "leg_title2_symb_choro",
        value = gsub("\n", "\\\\n", opts$leg_title[2] %||% "")
      )
      # TODO: update_leg_title_tooltip

      shiny::updateNumericInput(
        session,
        "leg_val_rnd_symb_choro",
        value = opts$leg_val_rnd %||%
          arg_default(mapsf::mf_symb_choro, "leg_val_rnd")
      )
      # TODO: update_leg_val_rnd_tooltip

      shiny::updateTextInput(
        session,
        "leg_val_dec_symb_choro",
        value = opts$leg_val_dec %||%
          arg_default(mapsf::mf_symb_choro, "leg_val_dec")
      )
      # TODO: update_leg_val_dec_tooltip

      shiny::updateTextInput(
        session,
        "leg_val_big_symb_choro",
        value = opts$leg_val_big %||%
          arg_default(mapsf::mf_symb_choro, "leg_val_big")
      )
      # TODO: update_leg_val_big_tooltip

      shiny::updateCheckboxInput(
        session,
        "leg_frame_symb_choro",
        value = opts$leg_frame[1] %||%
          arg_default(mapsf::mf_symb_choro, "leg_frame")[1]
      )
      update_leg_frame_tooltip(
        opts$leg_frame[1] %||%
          arg_default(mapsf::mf_symb_choro, "leg_frame")[1],
        "symb_choro",
        50
      )

      symb_choro_border_col_mod$set_color(opts$border)
      update_border_tooltip(opts$border, "symb_choro", 50)
    }

    prefill_label <- function(opts = list()) {
      shiny::updateNumericInput(
        session,
        "cex_label",
        value = opts$cex %||% arg_default(mapsf::mf_label, "cex")
      )
      colourpicker::updateColourInput(
        session,
        "label_col",
        value = opts$label_col
      )
      shiny::updateCheckboxInput(
        session,
        "overlap_label",
        value = opts$overlap %||% arg_default(mapsf::mf_label, "overlap")
      )
    }

    # Reactive to track if we are currently pre-filling inputs to
    # avoid triggering updates while doing so
    is_prefilling_r <- shiny::reactiveVal(FALSE)

    # Prefill all inputs each time the panel is opened.
    # Triggered by prefill_trigger (a counter) so it fires even when the
    # same layer is opened twice in a row
    shiny::observeEvent(
      prefill_trigger(),
      {
        layer <- editing_layer_r()
        shiny::req(layer)

        # Raise the flag before queuing any input updates
        is_prefilling_r(TRUE)

        shiny::updateSelectInput(session, "type", selected = layer$type)
        updatePortrayalInput(session, "type_x", layer$type)
        shiny::updateSelectInput(
          session,
          "type_geom",
          selected = layer$type_geom
        )

        # Populate variable choices based on the layer's data and map type
        dl <- data_list_rv()

        if (layer$type %in% c("prop_choro", "prop_typo", "symb_choro")) {
          # Bivariate types: populate var1 and var2 selectors
          bvars <- get_vars_for_bivariate_type(dl, layer$data_name, layer$type)
          shiny::updateSelectInput(
            session,
            "var1",
            choices = bvars$var1,
            selected = layer$var[1]
          )
          shiny::updateSelectInput(
            session,
            "var2",
            choices = bvars$var2,
            selected = layer$var[2]
          )
          shiny::updateSelectInput(
            session,
            "var",
            choices = character(0),
            selected = NULL
          )
          shiny::updateCheckboxInput(
            session,
            "has_na",
            value = has_missing_values(
              sf::st_drop_geometry(dl[[layer$data_name]]),
              layer$var[2]
            )
          )
        } else {
          vars <- get_vars_for_type(dl, layer$data_name, layer$type)
          if (layer$type != "base") {
            shiny::updateSelectInput(
              session,
              "var",
              choices = vars,
              selected = layer$var
            )
            shiny::updateCheckboxInput(
              session,
              "has_na",
              value = has_missing_values(
                sf::st_drop_geometry(dl[[layer$data_name]]),
                layer$var
              )
            )
          } else {
            shiny::updateSelectInput(
              session,
              "var",
              choices = character(0),
              selected = NULL
            )
          }
        }

        # Prefill options that are not mf_map options
        shiny::updateCheckboxInput(
          session,
          'shadow',
          value = !is.null(layer$shadow)
        )
        shiny::updateNumericInput(
          session,
          "shadow_cex",
          value = layer$shadow$cex %||% 1
        )
        shadow_col_mod$set_color(
          if (!is.null(layer$shadow)) layer$shadow$col else NULL
        )

        # Prefill type-specific options and tooltips from the layer's current state
        switch(
          layer$type,
          base = prefill_base(layer$options),
          choro = prefill_choro(layer$options),
          prop = prefill_prop(layer$options),
          typo = prefill_typo(layer$options),
          grad = prefill_grad(layer$options),
          symb = prefill_symb(layer$options),
          prop_choro = prefill_prop_choro(layer$options),
          prop_typo = prefill_prop_typo(layer$options),
          symb_choro = prefill_symb_choro(layer$options),
          label = prefill_label(layer$options)
        )
      },
      ignoreNULL = TRUE,
      ignoreInit = FALSE
    )

    # Update variable choices when the user manually changes the map type.
    # If the change is programmatic (prefill), lower the flag and skip.
    shiny::observeEvent(
      input$type,
      {
        # Ignore the empty placeholder value (initial state before any selection)
        if (is.null(input$type) || input$type == "") {
          return()
        }

        # isolate() avoids taking a reactive dependency on is_prefilling_r,
        # which would cause this observer to re-fire whenever the flag changes.
        if (shiny::isolate(is_prefilling_r())) {
          # Flag is intentionally NOT reset here - the debounced observer owns
          # that responsibility after absorbing the full prefill burst
          return()
        }

        # If there is a toast displayed about a message reported while running a mapsf function
        # (e.g. "The length of pch does not match the number of modalities. Etc."),
        # remove it when we change portrayal type as it is no longer relevant and can be confusing
        bslib::hide_toast(id = "notification-render-message")

        layer <- editing_layer_r()
        shiny::req(layer)
        dl <- data_list_rv()
        shiny::req(layer$data_name %in% names(dl))

        if (input$type == "base") {
          shiny::updateSelectInput(
            session,
            "var",
            choices = character(0),
            selected = NULL
          )
          prefill_base()
          return()
        }

        # We don't want shadows for the various "symbol" portrayal types
        if (
          input$type == "prop" ||
            input$type == "symb" ||
            input$type == "grad" ||
            input$type == "prop_choro" ||
            input$type == "prop_typo" ||
            input$type == "symb_choro" ||
            input$type == "label"
        ) {
          shiny::updateCheckboxInput(session, "shadow", value = FALSE)
        }

        if (input$type %in% c("prop_choro", "prop_typo", "symb_choro")) {
          # Bivariate type: populate var1/var2 selectors
          bvars <- get_vars_for_bivariate_type(dl, layer$data_name, input$type)
          if (length(bvars$var1) == 0 || length(bvars$var2) == 0) {
            shiny::updateSelectInput(session, "type", selected = "base")
            updatePortrayalInput(session, "type_x", "base")
            bslib::show_toast(
              toast = bslib::toast(
                i18n$t(
                  "No valid variables are available for this type of representation. Type reset to 'base'."
                ),
                duration_s = 20,
                id = "notification-portrayal",
                type = "warning",
                position = "top-center"
              )
            )
          } else {
            shiny::updateSelectInput(
              session,
              "var1",
              choices = bvars$var1,
              selected = bvars$var1[1]
            )
            shiny::updateSelectInput(
              session,
              "var2",
              choices = bvars$var2,
              selected = bvars$var2[1]
            )
          }
        } else {
          vars <- get_vars_for_type(dl, layer$data_name, input$type)

          if (length(vars) == 0) {
            shiny::updateSelectInput(session, "type", selected = "base")
            updatePortrayalInput(session, "type_x", "base")
            bslib::show_toast(
              toast = bslib::toast(
                i18n$t(
                  "No valid variables are available for this type of representation. Type reset to 'base'."
                ),
                duration_s = 20,
                id = "notification-portrayal",
                type = "warning",
                position = "top-center"
              )
            )
          } else {
            # Automatically select the first valid variable
            shiny::updateSelectInput(
              session,
              "var",
              choices = vars,
              selected = vars[1]
            )
          }
        }

        # After updating variable choices and selections,
        # prefill type-specific options and tooltips with defaults for the new type
        switch(
          input$type,
          choro = prefill_choro(),
          prop = prefill_prop(),
          typo = prefill_typo(),
          grad = prefill_grad(),
          symb = prefill_symb(),
          prop_choro = prefill_prop_choro(),
          prop_typo = prefill_prop_typo(),
          symb_choro = prefill_symb_choro(),
          label = prefill_label()
        )
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$type_x,
      {
        # Update the hidden input that triggers conditional panels and variable updates
        shiny::updateSelectInput(session, "type", selected = input$type_x)
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )

    var_changed_r <- shiny::reactive({
      list(input$var, input$var1, input$var2)
    })

    shiny::observeEvent(
      var_changed_r(),
      {
        shiny::req(input$type)
        if (input$type == "base") {
          shiny::updateCheckboxInput(
            session,
            "has_na",
            value = FALSE
          )
        } else if (input$type %in% c("prop_choro", "prop_typo", "symb_choro")) {
          shiny::updateCheckboxInput(
            session,
            "has_na",
            value = has_missing_values(
              sf::st_drop_geometry(data_list_rv()[[
                editing_layer_r()$data_name
              ]]),
              input$var1
            ) ||
              has_missing_values(
                sf::st_drop_geometry(data_list_rv()[[
                  editing_layer_r()$data_name
                ]]),
                input$var2
              )
          )
        } else {
          shiny::updateCheckboxInput(
            session,
            "has_na",
            value = has_missing_values(
              sf::st_drop_geometry(data_list_rv()[[
                editing_layer_r()$data_name
              ]]),
              input$var
            )
          )
        }
      },
      ignoreInit = TRUE
    )

    # Write current input values back into state$layers for the edited layer.
    # Called explicitly on apply/close to avoid overwriting state during prefill.
    save_layer <- function() {
      layer <- editing_layer_r()
      shiny::req(layer, input$type)
      current <- state$layers
      idx <- which(vapply(current, function(l) l$id, character(1)) == layer$id)
      shiny::req(length(idx) == 1)
      type_geom <- input$type_geom

      # Type of portrayal
      current[[idx]]$type <- input$type

      # Options that are not mf_map options
      if (isTRUE(input$shadow)) {
        current[[idx]]$shadow <- list(
          col = shadow_col_mod$value(),
          cex = as.numeric(input$shadow_cex %||% 1)
        )
      } else {
        current[[idx]]$shadow <- NULL
      }

      # Common options
      current[[idx]]$options <- list()
      current[[idx]]$options$alpha <- NULL

      # Type-specific options
      if (input$type == "base") {
        current[[idx]]$var <- NULL
        current[[idx]]$options$col <- input$col_base
        current[[idx]]$options$border <- input$border_base
        current[[idx]]$options$lwd <- as.numeric(input$lwd_base)
        if (type_geom == "POINT") {
          current[[idx]]$options$pch <- as.numeric(input$pch_base)
          current[[idx]]$options$cex <- as.numeric(input$cex_base)
        }
      } else if (input$type == "choro") {
        current[[idx]]$var <- input$var
        current[[idx]]$options$pal <- input$pal_choro
        current[[idx]]$options$rev <- input$rev_choro
        current[[idx]]$options$border <- choro_border_col_mod$value()
        current[[idx]]$options$alpha <- as.numeric(input$alpha_choro)
        if (type_geom == "POINT") {
          current[[idx]]$options$pch <- as.numeric(input$pch_choro)
          current[[idx]]$options$cex <- as.numeric(input$cex_choro)
        }
        current[[idx]]$options$lwd <- as.numeric(input$lwd_choro)
        current[[idx]]$options$col_na <- if (input$has_na) {
          input$col_na_choro
        } else {
          NULL
        }
        current[[idx]]$options$k <- if (
          !(input$breaks_choro %in% classification_no_k)
        ) {
          as.numeric(input$k_choro)
        } else {
          NULL
        }
        current[[idx]]$options$breaks <- input$breaks_choro
        current[[idx]]$options$leg_pos <- input$leg_pos_choro
        current[[idx]]$options$leg_title <- if (
          nzchar(input$leg_title_choro) > 0
        ) {
          gsub("\\\\n", "\n", input$leg_title_choro)
        } else {
          NULL
        }
        current[[idx]]$options$leg_val_rnd <- as.numeric(
          input$leg_val_rnd_choro
        )
        current[[idx]]$options$leg_val_dec <- input$leg_val_dec_choro
        current[[idx]]$options$leg_val_big <- input$leg_val_big_choro
        current[[idx]]$options$leg_no_data <- input$leg_no_data_choro
        current[[idx]]$options$leg_frame <- input$leg_frame_choro
      } else if (input$type == "typo") {
        current[[idx]]$var <- input$var
        current[[idx]]$options$pal <- input$pal_typo
        current[[idx]]$options$rev <- input$rev_typo
        current[[idx]]$options$alpha <- as.numeric(input$alpha_typo)
        current[[idx]]$options$lwd <- as.numeric(input$lwd_typo)
        if (type_geom == "POINT") {
          current[[idx]]$options$pch <- as.numeric(input$pch_typo)
          current[[idx]]$options$cex <- as.numeric(input$cex_typo)
        }
        current[[idx]]$options$col_na <- if (input$has_na) {
          input$col_na_typo
        } else {
          NULL
        }
        current[[idx]]$options$border <- typo_border_col_mod$value()
        current[[idx]]$options$leg_pos <- input$leg_pos_typo
        current[[idx]]$options$leg_title <- if (
          nzchar(input$leg_title_typo) > 0
        ) {
          gsub("\\\\n", "\n", input$leg_title_typo)
        } else {
          NULL
        }
        current[[idx]]$options$leg_no_data <- input$leg_no_data_typo
        current[[idx]]$options$leg_frame <- input$leg_frame_typo
      } else if (input$type == "prop") {
        current[[idx]]$var <- input$var
        current[[idx]]$options$symbol <- input$type_symbol_prop
        current[[idx]]$options$inches <- as.numeric(input$inches_prop)
        # current[[idx]]$options$alpha <- as.numeric(input$alpha_prop)
        current[[idx]]$options$lwd <- as.numeric(input$lwd_prop)
        current[[idx]]$options$col <- prop_fill_col_mod$value()
        current[[idx]]$options$border <- prop_border_col_mod$value()
        current[[idx]]$options$leg_pos <- input$leg_pos_prop
        current[[idx]]$options$leg_title <- if (
          nzchar(input$leg_title_prop) > 0
        ) {
          gsub("\\\\n", "\n", input$leg_title_prop)
        } else {
          NULL
        }
        current[[idx]]$options$leg_val_rnd <- as.numeric(input$leg_val_rnd_prop)
        current[[idx]]$options$leg_val_dec <- input$leg_val_dec_prop
        current[[idx]]$options$leg_val_big <- input$leg_val_big_prop
        current[[idx]]$options$leg_frame <- input$leg_frame_prop
      } else if (input$type == "grad") {
        current[[idx]]$var <- input$var
        current[[idx]]$options$pch <- as.numeric(input$pch_grad)
        # current[[idx]]$options$alpha <- as.numeric(input$alpha_grad)
        current[[idx]]$options$lwd <- as.numeric(input$lwd_grad)
        current[[idx]]$options$col <- grad_fill_col_mod$value()
        current[[idx]]$options$border <- grad_border_col_mod$value()
        current[[idx]]$options$k <- if (
          !(input$breaks_grad %in% classification_no_k)
        ) {
          as.numeric(input$k_grad)
        } else {
          NULL
        }
        current[[idx]]$options$breaks <- input$breaks_grad
        current[[idx]]$options$leg_pos <- input$leg_pos_grad
        current[[idx]]$options$leg_title <- if (
          nzchar(input$leg_title_grad) > 0
        ) {
          gsub("\\\\n", "\n", input$leg_title_grad)
        } else {
          NULL
        }
        current[[idx]]$options$leg_val_rnd <- as.numeric(input$leg_val_rnd_grad)
        current[[idx]]$options$leg_val_dec <- input$leg_val_dec_grad
        current[[idx]]$options$leg_val_big <- input$leg_val_big_grad
        current[[idx]]$options$leg_frame <- input$leg_frame_grad
      } else if (input$type == "symb") {
        current[[idx]]$var <- input$var
        current[[idx]]$options$pch <- if (length(input$pch_symb) == 0) {
          NULL
        } else {
          as.numeric(input$pch_symb)
        }
        current[[idx]]$options$alpha <- as.numeric(input$alpha_symb)
        current[[idx]]$options$cex <- as.numeric(input$cex_symb)
        current[[idx]]$options$lwd <- as.numeric(input$lwd_symb)
        current[[idx]]$options$col_na <- if (input$has_na) {
          input$col_na_symb
        } else {
          NULL
        }
        current[[idx]]$options$pch_na <- if (input$has_na) {
          as.numeric(input$pch_na_symb)
        } else {
          NULL
        }
        current[[idx]]$options$cex_na <- if (input$has_na) {
          as.numeric(input$cex_na_symb)
        } else {
          NULL
        }
        current[[idx]]$options$border <- symb_border_col_mod$value()
        current[[idx]]$options$pal <- input$pal_symb
        current[[idx]]$options$rev <- input$rev_symb
        current[[idx]]$options$leg_pos <- input$leg_pos_symb
        current[[idx]]$options$leg_title <- if (
          nzchar(input$leg_title_symb) > 0
        ) {
          gsub("\\\\n", "\n", input$leg_title_symb)
        } else {
          NULL
        }
        current[[idx]]$options$leg_no_data <- input$leg_no_data_symb
        current[[idx]]$options$leg_frame <- input$leg_frame_symb
      } else if (input$type == "prop_choro") {
        current[[idx]]$var <- c(input$var1, input$var2)
        current[[idx]]$options$symbol <- input$type_symbol_prop_choro
        current[[idx]]$options$inches <- as.numeric(input$inches_prop_choro)
        current[[idx]]$options$pal <- input$pal_prop_choro
        current[[idx]]$options$rev <- input$rev_prop_choro
        current[[idx]]$options$alpha <- as.numeric(input$alpha_prop_choro)
        current[[idx]]$options$lwd <- as.numeric(input$lwd_prop_choro)
        current[[idx]]$options$col_na <- if (input$has_na) {
          input$col_na_prop_choro
        } else {
          NULL
        }
        current[[idx]]$options$border <- prop_choro_border_col_mod$value()
        current[[idx]]$options$k <- if (
          !(input$breaks_prop_choro %in% classification_no_k)
        ) {
          as.numeric(input$k_prop_choro)
        } else {
          NULL
        }
        current[[idx]]$options$breaks <- input$breaks_prop_choro
        current[[idx]]$options$leg_pos <- input$leg_pos_prop_choro
        current[[idx]]$options$leg_title <- c(
          if (nzchar(input$leg_title1_prop_choro) > 0) {
            gsub("\\\\n", "\n", input$leg_title1_prop_choro)
          } else {
            NULL
          },
          if (nzchar(input$leg_title2_prop_choro) > 0) {
            gsub("\\\\n", "\n", input$leg_title2_prop_choro)
          } else {
            NULL
          }
        )
        current[[idx]]$options$leg_val_rnd <- c(
          as.numeric(input$leg_val_rnd1_prop_choro),
          as.numeric(input$leg_val_rnd2_prop_choro)
        )
        current[[idx]]$options$leg_val_dec <- input$leg_val_dec_prop_choro
        current[[idx]]$options$leg_val_big <- input$leg_val_big_prop_choro
        current[[idx]]$options$leg_no_data <- input$leg_no_data_prop_choro
        current[[idx]]$options$leg_frame <- c(
          input$leg_frame_prop_choro,
          input$leg_frame_prop_choro
        )
      } else if (input$type == "prop_typo") {
        current[[idx]]$var <- c(input$var1, input$var2)
        current[[idx]]$options$symbol <- input$type_symbol_prop_typo
        current[[idx]]$options$inches <- as.numeric(input$inches_prop_typo)
        current[[idx]]$options$pal <- input$pal_prop_typo
        current[[idx]]$options$rev <- input$rev_prop_typo
        current[[idx]]$options$alpha <- as.numeric(input$alpha_prop_typo)
        current[[idx]]$options$lwd <- as.numeric(input$lwd_prop_typo)
        current[[idx]]$options$col_na <- if (input$has_na) {
          input$col_na_prop_typo
        } else {
          NULL
        }
        current[[idx]]$options$border <- prop_typo_border_col_mod$value()
        current[[idx]]$options$leg_pos <- input$leg_pos_prop_typo
        current[[idx]]$options$leg_title <- c(
          if (nzchar(input$leg_title1_prop_typo) > 0) {
            gsub("\\\\n", "\n", input$leg_title1_prop_typo)
          } else {
            NULL
          },
          if (nzchar(input$leg_title2_prop_typo) > 0) {
            gsub("\\\\n", "\n", input$leg_title2_prop_typo)
          } else {
            NULL
          }
        )
        current[[idx]]$options$leg_val_dec <- input$leg_val_dec_prop_typo
        current[[idx]]$options$leg_val_big <- input$leg_val_big_prop_typo
        current[[idx]]$options$leg_no_data <- input$leg_no_data_prop_typo
        current[[idx]]$options$leg_frame <- c(
          input$leg_frame_prop_typo,
          input$leg_frame_prop_typo
        )
      } else if (input$type == "symb_choro") {
        current[[idx]]$var <- c(input$var1, input$var2)
        current[[idx]]$options$pch <- if (length(input$pch_symb_choro) == 0) {
          NULL
        } else {
          as.numeric(input$pch_symb_choro)
        }
        current[[idx]]$options$pal <- input$pal_symb_choro
        current[[idx]]$options$rev <- input$rev_symb_choro
        current[[idx]]$options$alpha <- as.numeric(input$alpha_symb_choro)
        current[[idx]]$options$lwd <- as.numeric(input$lwd_symb_choro)
        current[[idx]]$options$k <- if (
          !(input$breaks_symb_choro %in% classification_no_k)
        ) {
          as.numeric(input$k_symb_choro)
        } else {
          NULL
        }
        current[[idx]]$options$breaks <- input$breaks_symb_choro
        current[[idx]]$options$leg_pos <- input$leg_pos_symb_choro
        current[[idx]]$options$leg_title <- c(
          if (nzchar(input$leg_title1_symb_choro) > 0) {
            gsub("\\\\n", "\n", input$leg_title1_symb_choro)
          } else {
            NULL
          },
          if (nzchar(input$leg_title2_symb_choro) > 0) {
            gsub("\\\\n", "\n", input$leg_title2_symb_choro)
          } else {
            NULL
          }
        )
        current[[idx]]$options$leg_val_rnd <- as.numeric(
          input$leg_val_rnd_symb_choro
        )
        current[[idx]]$options$leg_val_dec <- input$leg_val_dec_symb_choro
        current[[idx]]$options$leg_val_big <- input$leg_val_big_symb_choro
        current[[idx]]$options$leg_frame <- c(
          input$leg_frame_symb_choro,
          input$leg_frame_symb_choro
        )
      } else if (input$type == "label") {
        current[[idx]]$var <- input$var
        current[[idx]]$options$col <- label_col_mod$value()
        current[[idx]]$options$cex <- input$cex_label
        current[[idx]]$options$overlap <- input$overlap_label
      }

      state$layers <- current
    }

    # Aggregate all inputs that feed save_layer() into a single reactive so
    # debounce() has a single signal to throttle
    # Beware that any missing input here will cause the save_layer() observer
    # to not react to changes in that input, which may lead to hard-to-debug
    # issues...
    # TODO: consider a more robust approach or consider to add some kind of validation
    #       to ensure all relevant inputs are included here
    all_inputs_r <- shiny::reactive({
      list(
        type = input$type,
        type_geom = input$type_geom,
        shadow = input$shadow,
        shadow_cex = input$shadow_cex,
        shadow_col = shadow_col_mod$value(),
        var = input$var,
        var1 = input$var1,
        var2 = input$var2,

        # base
        col_base = input$col_base,
        border_base = input$border_base,
        lwd_base = input$lwd_base,
        pch_base = input$pch_base,
        cex_base = input$cex_base,

        # choro
        pal_choro = input$pal_choro,
        rev_choro = input$rev_choro,
        alpha_choro = input$alpha_choro,
        lwd_choro = input$lwd_choro,
        border_choro = choro_border_col_mod$value(),
        col_na_choro = input$col_na_choro,
        k_choro = input$k_choro,
        breaks_choro = input$breaks_choro,
        cex_choro = input$cex_choro,
        pch_choro = input$pch_choro,
        # leg_pos_choro = input$leg_pos_choro,
        leg_title_choro = input$leg_title_choro,
        leg_val_rnd_choro = input$leg_val_rnd_choro,
        leg_val_dec_choro = input$leg_val_dec_choro,
        leg_val_big_choro = input$leg_val_big_choro,
        leg_no_data_choro = input$leg_no_data_choro,
        leg_frame_choro = input$leg_frame_choro,

        # prop
        type_symbol_prop = input$type_symbol_prop,
        inches_prop = input$inches_prop,
        # alpha_prop = input$alpha_prop,
        lwd_prop = input$lwd_prop,
        col_prop = prop_fill_col_mod$value(),
        border_prop = prop_border_col_mod$value(),
        # leg_pos_prop = input$leg_pos_prop,
        leg_title_prop = input$leg_title_prop,
        leg_val_rnd_prop = input$leg_val_rnd_prop,
        leg_val_dec_prop = input$leg_val_dec_prop,
        leg_val_big_prop = input$leg_val_big_prop,
        leg_frame_prop = input$leg_frame_prop,

        # typo
        pal_typo = input$pal_typo,
        rev_typo = input$rev_typo,
        alpha_typo = input$alpha_typo,
        lwd_typo = input$lwd_typo,
        col_na_typo = input$col_na_typo,
        border_typo = typo_border_col_mod$value(),
        cex_typo = input$cex_typo,
        pch_typo = input$pch_typo,
        # leg_pos_typo = input$leg_pos_typo,
        leg_title_typo = input$leg_title_typo,
        leg_no_data_typo = input$leg_no_data_typo,
        leg_frame_typo = input$leg_frame_typo,

        # grad
        pch_grad = input$pch_grad,
        # alpha_grad = input$alpha_grad,
        lwd_grad = input$lwd_grad,
        col_grad = grad_fill_col_mod$value(),
        border_grad = grad_border_col_mod$value(),
        k_grad = input$k_grad,
        breaks_grad = input$breaks_grad,
        # leg_pos_grad = input$leg_pos_grad,
        leg_title_grad = input$leg_title_grad,
        leg_val_rnd_grad = input$leg_val_rnd_grad,
        leg_val_dec_grad = input$leg_val_dec_grad,
        leg_val_big_grad = input$leg_val_big_grad,
        leg_frame_grad = input$leg_frame_grad,

        # symb
        pch_symb = input$pch_symb,
        alpha_symb = input$alpha_symb,
        cex_symb = input$cex_symb,
        lwd_symb = input$lwd_symb,
        col_na_symb = input$col_na_symb,
        pch_na_symb = input$pch_na_symb,
        cex_na_symb = input$cex_na_symb,
        border_symb = symb_border_col_mod$value(),
        pal_symb = input$pal_symb,
        rev_symb = input$rev_symb,
        # leg_pos_symb = input$leg_pos_symb,
        leg_title_symb = input$leg_title_symb,
        leg_no_data_symb = input$leg_no_data_symb,
        leg_frame_symb = input$leg_frame_symb,

        # prop_choro
        type_symbol_prop_choro = input$type_symbol_prop_choro,
        inches_prop_choro = input$inches_prop_choro,
        pal_prop_choro = input$pal_prop_choro,
        rev_prop_choro = input$rev_prop_choro,
        alpha_prop_choro = input$alpha_prop_choro,
        lwd_prop_choro = input$lwd_prop_choro,
        border_prop_choro = prop_choro_border_col_mod$value(),
        k_prop_choro = input$k_prop_choro,
        breaks_prop_choro = input$breaks_prop_choro,
        # leg_pos_prop_choro = input$leg_pos_prop_choro,
        leg_title1_prop_choro = input$leg_title1_prop_choro,
        leg_title2_prop_choro = input$leg_title2_prop_choro,
        leg_val_rnd1_prop_choro = input$leg_val_rnd1_prop_choro,
        leg_val_rnd2_prop_choro = input$leg_val_rnd2_prop_choro,
        leg_val_dec_prop_choro = input$leg_val_dec_prop_choro,
        leg_val_big_prop_choro = input$leg_val_big_prop_choro,
        leg_no_data_prop_choro = input$leg_no_data_prop_choro,
        leg_frame_prop_choro = input$leg_frame_prop_choro,

        # prop_typo
        type_symbol_prop_typo = input$type_symbol_prop_typo,
        inches_prop_typo = input$inches_prop_typo,
        pal_prop_typo = input$pal_prop_typo,
        rev_prop_typo = input$rev_prop_typo,
        alpha_prop_typo = input$alpha_prop_typo,
        lwd_prop_typo = input$lwd_prop_typo,
        col_na_prop_typo = input$col_na_prop_typo,
        border_prop_typo = prop_typo_border_col_mod$value(),
        # leg_pos_prop_typo = input$leg_pos_prop_typo,
        leg_title1_prop_typo = input$leg_title1_prop_typo,
        leg_title2_prop_typo = input$leg_title2_prop_typo,
        leg_val_dec_prop_typo = input$leg_val_dec_prop_typo,
        leg_val_big_prop_typo = input$leg_val_big_prop_typo,
        leg_no_data_prop_typo = input$leg_no_data_prop_typo,
        leg_frame_prop_typo = input$leg_frame_prop_typo,

        # symb_choro
        pch_symb_choro = input$pch_symb_choro,
        pal_symb_choro = input$pal_symb_choro,
        rev_symb_choro = input$rev_symb_choro,
        alpha_symb_choro = input$alpha_symb_choro,
        lwd_symb_choro = input$lwd_symb_choro,
        k_symb_choro = input$k_symb_choro,
        breaks_symb_choro = input$breaks_symb_choro,
        border_symb_choro = symb_choro_border_col_mod$value(),
        # leg_pos_symb_choro = input$leg_pos_symb_choro,
        leg_title1_symb_choro = input$leg_title1_symb_choro,
        leg_title2_symb_choro = input$leg_title2_symb_choro,
        leg_val_rnd1_symb_choro = input$leg_val_rnd1_symb_choro,
        leg_val_rnd2_symb_choro = input$leg_val_rnd2_symb_choro,
        leg_val_dec_symb_choro = input$leg_val_dec_symb_choro,
        leg_val_big_symb_choro = input$leg_val_big_symb_choro,
        leg_frame_symb_choro = input$leg_frame_symb_choro,

        # label
        cex_label = input$cex_label,
        col_label = label_col_mod$value(),
        overlap_label = input$overlap_label
      )
    })

    # Handle input change for the various legend position selectors in a similar way
    # to avoid code duplication
    inputs <- c(
      "leg_pos_choro",
      "leg_pos_prop",
      "leg_pos_typo",
      "leg_pos_grad",
      "leg_pos_symb",
      "leg_pos_prop_choro",
      "leg_pos_prop_typo",
      "leg_pos_symb_choro"
    )
    lapply(inputs, function(input_id) {
      shiny::observeEvent(input[[input_id]], {
        if (input[[input_id]] == "interactive") {
          shinyjs::runjs(
            "document.getElementById('main').classList.add('cursor-crosshair');"
          )
          bslib::show_toast(
            toast = bslib::toast(
              i18n$t(
                "Please click on the map to set the position of the legend."
              ),
              duration_s = NA,
              id = "notification-legend",
              type = "info",
              position = "top-center"
            )
          )
          click <- shiny::reactiveVal(NULL)
          click_observer <- shiny::observeEvent(
            map_click(),
            {
              bslib::hide_toast(id = "notification-legend")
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
                update_choices <- c(legend_positions, new_choice)
                shiny::updateSelectInput(
                  session,
                  input_id,
                  choices = update_choices,
                  selected = new_choice
                )
                click_observer$destroy()
              }
            },
            ignoreInit = TRUE
          )
        } else {
          save_layer()
        }

        update_leg_pos_tooltip(
          input[[input_id]],
          gsub("leg_pos_", "", input_id),
          0
        )
      })
    })

    # TODO: adapt the debounce delay if needed (as this is crucial for UX
    #       as we want to avoid both excessive lag and excessive saves
    #       during prefill...)
    all_inputs_debounced_r <- shiny::debounce(all_inputs_r, 360)

    shiny::observeEvent(
      all_inputs_debounced_r(),
      {
        # If the debounce window absorbed a prefill burst, swallow this
        # notification and lower the flag... the next genuine user edit will
        # fire a clean save
        if (shiny::isolate(is_prefilling_r())) {
          is_prefilling_r(FALSE)
          return()
        }
        shiny::req(input$type, input$type != "")
        save_layer()
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )

    # Modal for showing variable distribution for portrayal type with a classification
    sapply(
      c("choro", "grad", "prop_choro", "symb_choro"),
      function(tp) {
        v <- if (tp == "prop_choro" || tp == "symb_choro") "var2" else "var"
        shiny::observeEvent(input[[paste0("classes_modal_", tp)]], {
          shiny::showModal(
            shiny::modalDialog(
              shiny::tags$div(
                class = "d-flex gap-4 align-items-center justify-content-center w-100",
                shiny::selectInput(
                  session$ns(paste0("mod-breaks_", tp)),
                  i18n$t("Classification"),
                  choices = classification_methods,
                  selected = input[[paste0("breaks_", tp)]],
                  width = "40%",
                  selectize = FALSE
                ),
                shiny::conditionalPanel(
                  condition = sprintf(
                    "!(['q6', 'Q6', 'msd'].includes(input['%s']))",
                    session$ns(paste0("breaks_", tp))
                  ),
                  customNumericInput(
                    session$ns(paste0("mod-k_", tp)),
                    i18n$t("Number of classes"),
                    value = input[[paste0("k_", tp)]],
                    min = 2,
                    max = 9,
                    width = "100%"
                  )
                )
              ),
              shiny::plotOutput(session$ns(paste0("plot_mod_", tp))),
              size = "l",
              footer = shiny::modalButton(i18n$t("Close"))
            ),
            session = session
          )
        })

        shiny::observeEvent(input[[paste0("mod-k_", tp)]], {
          shiny::updateNumericInput(
            session,
            paste0("k_", tp),
            value = input[[paste0("mod-k_", tp)]]
          )
        })

        shiny::observeEvent(input[[paste0("mod-breaks_", tp)]], {
          shiny::updateSelectInput(
            session,
            paste0("breaks_", tp),
            selected = input[[paste0("mod-breaks_", tp)]]
          )
        })

        output[[paste0("plot_mod_", tp)]] <- shiny::renderPlot({
          ds <- data_list_rv()[[editing_layer_r()$data_name]]
          mapsf::mf_theme("base")
          mapsf::mf_distr(
            ds[[input[[v]]]],
            breaks = mapsf::mf_get_breaks(
              ds[[input[[v]]]],
              input[[paste0("mod-k_", tp)]],
              input[[paste0("mod-breaks_", tp)]]
            ),
            # pal = input[[paste0("pal_", tp)]],
            main = input[[v]],
            yaxt = FALSE
          )
        })
      }
    )

    # Close the panel when the user clicks "Fermer"
    shiny::observeEvent(input$close, {
      close_panel(FALSE)
    })
  })
}

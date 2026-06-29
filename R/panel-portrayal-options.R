options_base_ui <- function(ns, i18n) {
  return(
    shiny::tagList(
      shiny::tags$div(
        class = "d-flex gap-4 align-items-center w-100",
        colourpicker::colourInput(
          inputId = ns("col_base"),
          label = bslib::tooltip(
            i18n$t("Fill color"),
            shiny::span(id = ns("col_base_tooltip"), shiny::tags$b("col"))
          ),
          value = "#CCCCCC",
          allowTransparent = TRUE,
          width = "100%"
        ),
        colourpicker::colourInput(
          inputId = ns("border_base"),
          label = bslib::tooltip(
            i18n$t("Border color"),
            shiny::span(id = ns("border_base_tooltip"), shiny::tags$b("border"))
          ),
          value = "#333333",
          allowTransparent = TRUE,
          width = "100%"
        ),
      ),
      customNumericInput(
        ns("lwd_base"),
        bslib::tooltip(
          i18n$t("Line width"),
          shiny::span(id = ns("lwd_base_tooltip"), shiny::tags$b("lwd"))
        ),
        value = 0.7,
        min = 0,
        step = 0.1,
        width = "100%"
      ),
      shiny::tags$div(
        shiny::conditionalPanel(
          condition = sprintf("input['%s'] == 'POINT'", ns("type_geom")),
          shiny::selectInput(
            ns("pch_base"),
            bslib::tooltip(
              i18n$t("Symbol type"),
              shiny::span(id = ns("pch_base_tooltip"), shiny::tags$b("pch"))
            ),
            width = "100%",
            choices = prepare_pch_types(i18n),
            selectize = FALSE
          ),
          customNumericInput(
            ns("cex_base"),
            bslib::tooltip(
              i18n$t("Symbol size"),
              shiny::span(id = ns("cex_base_tooltip"), shiny::tags$b("cex"))
            ),
            value = 1,
            min = 0.1,
            step = 0.1,
            width = "100%"
          )
        )
      )
    )
  )
}

options_choro_legend_ui <- function(ns, i18n) {
  return(
    shiny::tagList(
      shiny::textInput(
        ns("leg_title_choro"),
        bslib::tooltip(
          i18n$t("Title"),
          shiny::span(
            id = ns("leg_title_choro_tooltip"),
            shiny::tags$b("leg_title")
          )
        ),
        value = "",
        width = "100%",
        placeholder = i18n$t("Leave empty for default title")
      ),
      shiny::tags$div(
        class = "d-flex gap-4 align-items-center w-100",
        shiny::selectInput(
          ns("leg_pos_choro"),
          bslib::tooltip(
            i18n$t("Position"),
            shiny::span(
              id = ns("leg_pos_choro_tooltip"),
              shiny::tags$b("leg_pos")
            )
          ),
          width = "100%",
          choices = legend_positions,
          selectize = FALSE
        ),
        customNumericInput(
          ns("leg_val_rnd_choro"),
          bslib::tooltip(
            i18n$t("Values rounding"),
            shiny::span(
              id = ns("leg_val_rnd_choro_tooltip"),
              shiny::tags$b("leg_val_rnd")
            )
          ),
          value = arg_default(mapsf::mf_choro, "leg_val_rnd"),
          min = -5,
          max = 5,
          step = 1,
          width = "100%"
        )
      ),
      shiny::tags$div(
        class = "d-flex gap-4 align-items-center w-100",
        shiny::textInput(
          ns("leg_val_dec_choro"),
          bslib::tooltip(
            i18n$t("Decimal separator"),
            shiny::span(
              id = ns("leg_val_dec_choro_tooltip"),
              shiny::tags$b("leg_val_dec")
            )
          ),
          width = "100%",
          value = arg_default(mapsf::mf_choro, "leg_val_dec")
        ),
        shiny::textInput(
          ns("leg_val_big_choro"),
          bslib::tooltip(
            i18n$t("Thousands separator"),
            shiny::span(
              id = ns("leg_val_big_choro_tooltip"),
              shiny::tags$b("leg_val_big")
            )
          ),
          width = "100%",
          value = arg_default(mapsf::mf_choro, "leg_val_big")
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == true", ns("has_na")),
        shiny::textInput(
          ns("leg_no_data_choro"),
          bslib::tooltip(
            i18n$t("Label for missing values"),
            shiny::span(
              id = ns("leg_no_data_choro_tooltip"),
              shiny::tags$b("leg_no_data")
            )
          ),
          width = "100%",
          value = arg_default(mapsf::mf_choro, "leg_no_data")
        )
      ),
      shiny::checkboxInput(
        ns("leg_frame_choro"),
        bslib::tooltip(
          i18n$t("Add a frame"),
          shiny::span(
            id = ns("leg_frame_choro_tooltip"),
            shiny::tags$b("leg_frame")
          )
        ),
        value = arg_default(mapsf::mf_choro, "leg_frame"),
        width = "100%"
      )
    )
  )
}

options_choro_ui <- function(ns, i18n) {
  return(
    shiny::tagList(
      shiny::tags$div(
        class = "d-flex gap-4 align-items-center w-100 checkbox-no-margin",
        shiny::selectInput(
          ns("pal_choro"),
          bslib::tooltip(
            i18n$t("Palette"),
            shiny::span(id = ns("pal_choro_tooltip"), shiny::tags$b("pal"))
          ),
          choices = grDevices::hcl.pals("sequential"),
          width = "100%",
          selectize = FALSE
        ),
        shiny::checkboxInput(
          ns("rev_choro"),
          bslib::tooltip(
            i18n$t("Reverse palette"),
            shiny::span(
              id = ns("rev_choro_tooltip"),
              shiny::tags$b("rev")
            )
          ),
          value = FALSE,
          width = "100%"
        ),
      ),
      shiny::tags$div(
        class = "d-flex gap-4 align-items-center w-100",
        shiny::selectInput(
          ns("breaks_choro"),
          bslib::tooltip(
            i18n$t("Classification"),
            shiny::span(
              id = ns("breaks_choro_tooltip"),
              shiny::tags$b("breaks")
            )
          ),
          choices = classification_methods,
          width = "100%",
          selectize = FALSE
        ),
        shiny::tags$div(
          class = "d-flex flex-row w-100",
          shiny::conditionalPanel(
            condition = sprintf(
              "!(['q6', 'Q6', 'msd'].includes(input['%s']))",
              ns("breaks_choro")
            ),
            style = "width: 90%",
            customNumericInput(
              ns("k_choro"),
              bslib::tooltip(
                i18n$t("Number of classes"),
                shiny::span(
                  id = ns("nbreaks_choro_tooltip"),
                  shiny::tags$b("nbreaks")
                )
              ),
              value = 5,
              min = 2,
              max = 9,
              width = "100%"
            )
          ),
          shiny::actionLink(
            inputId = ns("classes_modal_choro"),
            label = NULL,
            icon = phosphoricons::ph("chart-bar"),
            style = "width: 10%; padding-top: 32px; padding-left: 5px;"
          )
        )
      ),
      shiny::tags$div(
        shiny::conditionalPanel(
          condition = sprintf("input['%s'] == 'POINT'", ns("type_geom")),
          shiny::selectInput(
            ns("pch_choro"),
            bslib::tooltip(
              i18n$t("Symbol type"),
              shiny::span(id = ns("pch_choro_tooltip"), shiny::tags$b("pch"))
            ),
            width = "100%",
            choices = prepare_pch_types(i18n),
            selectize = FALSE
          ),
          customNumericInput(
            ns("cex_choro"),
            bslib::tooltip(
              i18n$t("Symbol size"),
              shiny::span(id = ns("cex_choro_tooltip"), shiny::tags$b("cex"))
            ),
            value = 1,
            min = 0.1,
            step = 0.1,
            width = "100%"
          )
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == true", ns("has_na")),
        colourpicker::colourInput(
          inputId = ns("col_na_choro"),
          label = bslib::tooltip(
            i18n$t("Color for missing values"),
            shiny::span(
              id = ns("col_na_choro_tooltip"),
              shiny::tags$b("col_na")
            )
          ),
          value = col2hex(arg_default(mapsf::mf_choro, "col_na")),
          allowTransparent = TRUE,
          width = "100%"
        ),
      ),
      shiny::tags$div(
        class = "d-flex gap-4 align-items-center w-100",
        customNumericInput(
          ns("alpha_choro"),
          bslib::tooltip(
            i18n$t("Fill opacity"),
            shiny::span(id = ns("alpha_choro_tooltip"), shiny::tags$b("alpha"))
          ),
          value = 1,
          min = 0,
          max = 1,
          step = 0.1,
          width = "100%"
        ),
        customNumericInput(
          ns("lwd_choro"),
          bslib::tooltip(
            i18n$t("Line width"),
            shiny::span(id = ns("lwd_choro_tooltip"), shiny::tags$b("lwd"))
          ),
          value = 0.7,
          min = 0,
          step = 0.1,
          width = "100%"
        ),
      ),
      toggle_color_ui(
        ns("choro_border_col"),
        bslib::tooltip(
          i18n$t("Custom border color"),
          shiny::span(
            id = ns("border_choro_tooltip"),
            shiny::tags$b("border")
          )
        ),
        direction = "up"
      )
    )
  )
}

options_prop_legend_ui <- function(ns, i18n) {
  return(
    shiny::tagList(
      shiny::textInput(
        ns("leg_title_prop"),
        bslib::tooltip(
          i18n$t("Title"),
          shiny::span(
            id = ns("leg_title_prop_tooltip"),
            shiny::tags$b("leg_title")
          )
        ),
        value = "",
        width = "100%",
        placeholder = i18n$t("Leave empty for default title")
      ),
      shiny::tags$div(
        class = "d-flex gap-4 align-items-center w-100",
        shiny::selectInput(
          ns("leg_pos_prop"),
          bslib::tooltip(
            i18n$t("Position"),
            shiny::span(
              id = ns("leg_pos_prop_tooltip"),
              shiny::tags$b("leg_pos")
            )
          ),
          width = "100%",
          choices = legend_positions,
          selectize = FALSE
        ),
        customNumericInput(
          ns("leg_val_rnd_prop"),
          bslib::tooltip(
            i18n$t("Values rounding"),
            shiny::span(
              id = ns("leg_val_rnd_prop_tooltip"),
              shiny::tags$b("leg_val_rnd")
            )
          ),
          value = arg_default(mapsf::mf_prop, "leg_val_rnd"),
          min = -5,
          max = 5,
          step = 1,
          width = "100%"
        )
      ),
      shiny::tags$div(
        class = "d-flex gap-4 align-items-center w-100",
        shiny::textInput(
          ns("leg_val_dec_prop"),
          bslib::tooltip(
            i18n$t("Decimal separator"),
            shiny::span(
              id = ns("leg_val_dec_prop_tooltip"),
              shiny::tags$b("leg_val_dec")
            )
          ),
          width = "100%",
          value = arg_default(mapsf::mf_prop, "leg_val_dec")
        ),
        shiny::textInput(
          ns("leg_val_big_prop"),
          bslib::tooltip(
            i18n$t("Thousands separator"),
            shiny::span(
              id = ns("leg_val_big_prop_tooltip"),
              shiny::tags$b("leg_val_big")
            )
          ),
          width = "100%",
          value = arg_default(mapsf::mf_prop, "leg_val_big")
        )
      ),
      shiny::checkboxInput(
        ns("leg_frame_prop"),
        bslib::tooltip(
          i18n$t("Add a frame"),
          shiny::span(
            id = ns("leg_frame_prop_tooltip"),
            shiny::tags$b("leg_frame")
          )
        ),
        value = arg_default(mapsf::mf_prop, "leg_frame"),
        width = "100%"
      )
    )
  )
}

options_prop_ui <- function(ns, i18n) {
  return(
    shiny::tagList(
      shiny::tags$div(
        class = "d-flex gap-4 align-items-center w-100",
        shiny::selectInput(
          ns("type_symbol_prop"),
          bslib::tooltip(
            i18n$t("Symbol type"),
            shiny::span(
              id = ns("symbol_prop_tooltip"),
              shiny::tags$b("symbol")
            )
          ),
          choices = c("circle", "square"),
          width = "100%",
          selectize = FALSE
        ),
        customNumericInput(
          ns("inches_prop"),
          bslib::tooltip(
            i18n$t("Size of biggest symbol"),
            shiny::span(id = ns("inches_prop_tooltip"), shiny::tags$b("inches"))
          ),
          value = arg_default(mapsf::mf_prop, "inches"),
          min = 0,
          max = 1,
          step = 0.01,
          width = "100%"
        )
      ),
      customNumericInput(
        ns("lwd_prop"),
        bslib::tooltip(
          i18n$t("Line width"),
          shiny::span(id = ns("lwd_prop_tooltip"), shiny::tags$b("lwd"))
        ),
        value = 0.7,
        min = 0,
        step = 0.1,
        width = "100%"
      ),
      toggle_color_ui(
        ns("prop_fill_col"),
        bslib::tooltip(
          i18n$t("Custom fill color"),
          shiny::span(id = ns("col_prop_tooltip"), shiny::tags$b("col"))
        ),
        direction = "up"
      ),
      toggle_color_ui(
        ns("prop_border_col"),
        bslib::tooltip(
          i18n$t("Custom border color"),
          shiny::span(
            id = ns("border_prop_tooltip"),
            shiny::tags$b("border")
          )
        ),
        direction = "up"
      )
    )
  )
}

options_typo_legend_ui <- function(ns, i18n) {
  return(
    shiny::tagList(
      shiny::tags$div(
        class = "d-flex gap-4 align-items-center w-100",
        shiny::textInput(
          ns("leg_title_typo"),
          bslib::tooltip(
            i18n$t("Title"),
            shiny::span(
              id = ns("leg_title_typo_tooltip"),
              shiny::tags$b("leg_title")
            )
          ),
          value = "",
          width = "100%",
          placeholder = i18n$t("Leave empty for default title")
        ),
        shiny::selectInput(
          ns("leg_pos_typo"),
          bslib::tooltip(
            i18n$t("Position"),
            shiny::span(
              id = ns("leg_pos_typo_tooltip"),
              shiny::tags$b("leg_pos")
            )
          ),
          width = "100%",
          choices = legend_positions,
          selectize = FALSE
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == true", ns("has_na")),
        shiny::textInput(
          ns("leg_no_data_typo"),
          bslib::tooltip(
            i18n$t("Label for missing values"),
            shiny::span(
              id = ns("leg_no_data_typo_tooltip"),
              shiny::tags$b("leg_no_data")
            )
          ),
          width = "100%",
          value = arg_default(mapsf::mf_typo, "leg_no_data")
        )
      ),
      shiny::checkboxInput(
        ns("leg_frame_typo"),
        bslib::tooltip(
          i18n$t("Add a frame"),
          shiny::span(
            id = ns("leg_frame_typo_tooltip"),
            shiny::tags$b("leg_frame")
          )
        ),
        value = arg_default(mapsf::mf_typo, "leg_frame"),
        width = "100%"
      )
    )
  )
}

options_typo_ui <- function(ns, i18n) {
  return(
    shiny::tagList(
      shiny::tags$div(
        class = "d-flex gap-4 align-items-center w-100 checkbox-no-margin",
        shiny::selectInput(
          ns("pal_typo"),
          bslib::tooltip(
            i18n$t("Palette"),
            shiny::span(id = ns("pal_typo_tooltip"), shiny::tags$b("pal"))
          ),
          choices = grDevices::hcl.pals("qualitative"),
          width = "100%",
          selectize = FALSE
        ),
        shiny::checkboxInput(
          ns("rev_typo"),
          bslib::tooltip(
            i18n$t("Reverse palette"),
            shiny::span(
              id = ns("rev_typo_tooltip"),
              shiny::tags$b("rev")
            )
          ),
          value = FALSE,
          width = "100%"
        ),
      ),
      shiny::tags$div(
        class = "d-flex gap-4 align-items-center w-100",
        customNumericInput(
          ns("alpha_typo"),
          bslib::tooltip(
            i18n$t("Fill opacity"),
            shiny::span(id = ns("alpha_typo_tooltip"), shiny::tags$b("alpha"))
          ),
          value = 1,
          min = 0,
          max = 1,
          step = 0.1,
          width = "100%"
        ),
        customNumericInput(
          ns("lwd_typo"),
          bslib::tooltip(
            i18n$t("Line width"),
            shiny::span(id = ns("lwd_typo_tooltip"), shiny::tags$b("lwd"))
          ),
          value = 0.7,
          min = 0,
          step = 0.1,
          width = "100%"
        ),
      ),
      shiny::tags$div(
        shiny::conditionalPanel(
          condition = sprintf("input['%s'] == 'POINT'", ns("type_geom")),
          shiny::selectInput(
            ns("pch_typo"),
            bslib::tooltip(
              i18n$t("Symbol type"),
              shiny::span(id = ns("pch_typo_tooltip"), shiny::tags$b("pch"))
            ),
            width = "100%",
            choices = prepare_pch_types(i18n),
            selectize = FALSE
          ),
          customNumericInput(
            ns("cex_typo"),
            bslib::tooltip(
              i18n$t("Symbol size"),
              shiny::span(id = ns("cex_typo_tooltip"), shiny::tags$b("cex"))
            ),
            value = 1,
            min = 0.1,
            step = 0.1,
            width = "100%"
          )
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == true", ns("has_na")),
        colourpicker::colourInput(
          inputId = ns("col_na_typo"),
          label = bslib::tooltip(
            i18n$t("Color for missing values"),
            shiny::span(id = ns("col_na_typo_tooltip"), shiny::tags$b("col_na"))
          ),
          value = col2hex(arg_default(mapsf::mf_typo, "col_na")),
          allowTransparent = TRUE,
          width = "100%"
        )
      ),
      toggle_color_ui(
        ns("typo_border_col"),
        bslib::tooltip(
          i18n$t("Custom border color"),
          shiny::span(
            id = ns("border_typo_tooltip"),
            shiny::tags$b("border")
          )
        ),
        direction = "up"
      )
    )
  )
}

options_grad_legend_ui <- function(ns, i18n) {
  return(
    shiny::tagList(
      shiny::textInput(
        ns("leg_title_grad"),
        bslib::tooltip(
          i18n$t("Title"),
          shiny::span(
            id = ns("leg_title_grad_tooltip"),
            shiny::tags$b("leg_title")
          )
        ),
        value = "",
        width = "100%",
        placeholder = i18n$t("Leave empty for default title")
      ),
      shiny::tags$div(
        class = "d-flex gap-4 align-items-center w-100",
        shiny::selectInput(
          ns("leg_pos_grad"),
          bslib::tooltip(
            i18n$t("Position"),
            shiny::span(
              id = ns("leg_pos_grad_tooltip"),
              shiny::tags$b("leg_pos")
            )
          ),
          width = "100%",
          choices = legend_positions,
          selectize = FALSE
        ),
        customNumericInput(
          ns("leg_val_rnd_grad"),
          bslib::tooltip(
            i18n$t("Values rounding"),
            shiny::span(
              id = ns("leg_val_rnd_grad_tooltip"),
              shiny::tags$b("leg_val_rnd")
            )
          ),
          value = arg_default(mapsf::mf_grad, "leg_val_rnd"),
          min = -5,
          max = 5,
          step = 1,
          width = "100%"
        )
      ),
      shiny::tags$div(
        class = "d-flex gap-4 align-items-center w-100",
        shiny::textInput(
          ns("leg_val_dec_grad"),
          bslib::tooltip(
            i18n$t("Decimal separator"),
            shiny::span(
              id = ns("leg_val_dec_grad_tooltip"),
              shiny::tags$b("leg_val_dec")
            )
          ),
          width = "100%",
          value = arg_default(mapsf::mf_grad, "leg_val_dec")
        ),
        shiny::textInput(
          ns("leg_val_big_grad"),
          bslib::tooltip(
            i18n$t("Thousands separator"),
            shiny::span(
              id = ns("leg_val_big_grad_tooltip"),
              shiny::tags$b("leg_val_big")
            )
          ),
          width = "100%",
          value = arg_default(mapsf::mf_grad, "leg_val_big")
        )
      ),
      shiny::checkboxInput(
        ns("leg_frame_grad"),
        bslib::tooltip(
          i18n$t("Add a frame"),
          shiny::span(
            id = ns("leg_frame_grad_tooltip"),
            shiny::tags$b("leg_frame")
          )
        ),
        value = arg_default(mapsf::mf_grad, "leg_frame"),
        width = "100%"
      )
    )
  )
}

options_grad_ui <- function(ns, i18n) {
  return(
    shiny::tagList(
      shiny::selectInput(
        ns("pch_grad"),
        bslib::tooltip(
          i18n$t("Symbol type"),
          shiny::span(id = ns("pch_grad_tooltip"), shiny::tags$b("pch"))
        ),
        width = "100%",
        choices = prepare_pch_types(i18n),
        selectize = FALSE
      ),
      shiny::tags$div(
        class = "d-flex gap-4 align-items-center w-100",
        shiny::selectInput(
          ns("breaks_grad"),
          bslib::tooltip(
            i18n$t("Classification"),
            shiny::span(id = ns("breaks_grad_tooltip"), shiny::tags$b("breaks"))
          ),
          choices = classification_methods,
          width = "100%",
          selectize = FALSE
        ),
        shiny::tags$div(
          class = "d-flex flex-row w-100",
          shiny::conditionalPanel(
            condition = sprintf(
              "!(['q6', 'Q6', 'msd'].includes(input['%s']))",
              ns("breaks_grad")
            ),
            style = "width: 90%",
            customNumericInput(
              ns("k_grad"),
              bslib::tooltip(
                i18n$t("Number of classes"),
                shiny::span(
                  id = ns("nbreaks_grad_tooltip"),
                  shiny::tags$b("nbreaks")
                )
              ),
              value = 5,
              min = 2,
              max = 9,
              width = "100%"
            ),
          ),
          shiny::actionLink(
            inputId = ns("classes_modal_grad"),
            label = NULL,
            icon = phosphoricons::ph("chart-bar"),
            style = "width: 10%; padding-top: 32px; padding-left: 5px;"
          )
        )
      ),
      customNumericInput(
        ns("lwd_grad"),
        bslib::tooltip(
          i18n$t("Line width"),
          shiny::span(id = ns("lwd_grad_tooltip"), shiny::tags$b("lwd"))
        ),
        value = 0.7,
        min = 0,
        step = 0.1,
        width = "100%"
      ),
      toggle_color_ui(
        ns("grad_fill_col"),
        bslib::tooltip(
          i18n$t("Custom fill color"),
          shiny::span(id = ns("col_grad_tooltip"), shiny::tags$b("col"))
        ),
        direction = "up"
      ),
      toggle_color_ui(
        ns("grad_border_col"),
        bslib::tooltip(
          i18n$t("Custom border color"),
          shiny::span(
            id = ns("border_grad_tooltip"),
            shiny::tags$b("border")
          )
        ),
        direction = "up"
      )
    )
  )
}

options_symb_legend_ui <- function(ns, i18n) {
  return(
    shiny::tagList(
      shiny::tags$div(
        class = "d-flex gap-4 align-items-center w-100",
        shiny::textInput(
          ns("leg_title_symb"),
          bslib::tooltip(
            i18n$t("Title"),
            shiny::span(
              id = ns("leg_title_symb_tooltip"),
              shiny::tags$b("leg_title")
            )
          ),
          value = "",
          width = "100%",
          placeholder = i18n$t("Leave empty for default title")
        ),
        shiny::selectInput(
          ns("leg_pos_symb"),
          bslib::tooltip(
            i18n$t("Position"),
            shiny::span(
              id = ns("leg_pos_symb_tooltip"),
              shiny::tags$b("leg_pos")
            )
          ),
          width = "100%",
          choices = legend_positions,
          selectize = FALSE
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == true", ns("has_na")),
        shiny::textInput(
          ns("leg_no_data_symb"),
          bslib::tooltip(
            i18n$t("Label for missing values"),
            shiny::span(
              id = ns("leg_no_data_symb_tooltip"),
              shiny::tags$b("leg_no_data")
            )
          ),
          width = "100%",
          value = arg_default(mapsf::mf_symb, "leg_no_data")
        )
      ),
      shiny::checkboxInput(
        ns("leg_frame_symb"),
        bslib::tooltip(
          i18n$t("Add a frame"),
          shiny::span(
            id = ns("leg_frame_symb_tooltip"),
            shiny::tags$b("leg_frame")
          )
        ),
        value = arg_default(mapsf::mf_symb, "leg_frame"),
        width = "100%"
      )
    )
  )
}

options_symb_ui <- function(ns, i18n) {
  return(
    shiny::tagList(
      # TODO: display a message if the length of pch doesn't match the number of modalities
      shiny::selectInput(
        ns("pch_symb"),
        bslib::tooltip(
          i18n$t("Symbol type"),
          shiny::span(id = ns("pch_symb_tooltip"), shiny::tags$b("pch"))
        ),
        width = "100%",
        choices = prepare_pch_types(i18n),
        selected = NULL,
        multiple = TRUE,
        selectize = FALSE
      ),
      shiny::tags$div(
        class = "d-flex gap-4 align-items-center w-100 checkbox-no-margin",
        shiny::selectInput(
          ns("pal_symb"),
          bslib::tooltip(
            i18n$t("Palette"),
            shiny::span(id = ns("pal_symb_tooltip"), shiny::tags$b("pal"))
          ),
          choices = grDevices::hcl.pals("qualitative"),
          width = "100%",
          selectize = FALSE
        ),
        shiny::checkboxInput(
          ns("rev_symb"),
          bslib::tooltip(
            i18n$t("Reverse palette"),
            shiny::span(
              id = ns("rev_symb_tooltip"),
              shiny::tags$b("rev")
            )
          ),
          value = FALSE,
          width = "100%"
        ),
      ),
      shiny::tags$div(
        customNumericInput(
          ns("cex_symb"),
          bslib::tooltip(
            i18n$t("Symbol size"),
            shiny::span(id = ns("cex_symb_tooltip"), shiny::tags$b("cex"))
          ),
          value = arg_default(mapsf::mf_symb, "cex"),
          min = 0.1,
          step = 0.1,
          width = "100%"
        ),
      ),
      shiny::tags$div(
        class = "d-flex gap-4 align-items-center w-100",
        customNumericInput(
          ns("alpha_symb"),
          bslib::tooltip(
            i18n$t("Fill opacity"),
            shiny::span(id = ns("alpha_symb_tooltip"), shiny::tags$b("alpha"))
          ),
          value = 1,
          min = 0,
          max = 1,
          step = 0.1,
          width = "100%"
        ),
        customNumericInput(
          ns("lwd_symb"),
          bslib::tooltip(
            i18n$t("Line width"),
            shiny::span(id = ns("lwd_symb_tooltip"), shiny::tags$b("lwd"))
          ),
          value = 0.7,
          min = 0,
          step = 0.1,
          width = "100%"
        ),
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == true", ns("has_na")),
        shiny::selectInput(
          ns("pch_na_symb"),
          bslib::tooltip(
            i18n$t("Symbol type for missing values"),
            shiny::span(
              id = ns("pch_na_symb_tooltip"),
              shiny::tags$b("pch_na")
            )
          ),
          width = "100%",
          choices = prepare_pch_types(i18n),
          selected = 25, # TODO: should be arg_default(mapsf::mf_symb, "pch_na"),
          selectize = FALSE
        ),
        shiny::tags$div(
          class = "d-flex gap-4 align-items-center w-100",
          colourpicker::colourInput(
            inputId = ns("col_na_symb"),
            label = bslib::tooltip(
              i18n$t("Color for missing values"),
              shiny::span(
                id = ns("col_na_symb_tooltip"),
                shiny::tags$b("col_na")
              )
            ),
            value = col2hex(arg_default(mapsf::mf_symb, "col_na")),
            allowTransparent = TRUE,
            width = "100%"
          ),
          customNumericInput(
            ns("cex_na_symb"),
            bslib::tooltip(
              i18n$t("Symbol size for missing values"),
              shiny::span(
                id = ns("cex_na_symb_tooltip"),
                shiny::tags$b("cex_na")
              )
            ),
            value = arg_default(mapsf::mf_symb, "cex_na"),
            min = 0.1,
            step = 0.1,
            width = "100%"
          )
        )
      ),
      toggle_color_ui(
        ns("symb_border_col"),
        bslib::tooltip(
          i18n$t("Custom border color"),
          shiny::span(
            id = ns("border_symb_tooltip"),
            shiny::tags$b("border")
          )
        ),
        direction = "up"
      )
    )
  )
}

options_prop_choro_ui <- function(ns, i18n) {
  shiny::tagList(
    # Prop part: symbol type
    shiny::tags$div(
      class = "d-flex gap-4 align-items-center w-100",
      shiny::selectInput(
        ns("type_symbol_prop_choro"),
        bslib::tooltip(
          i18n$t("Symbol type"),
          shiny::span(
            id = ns("symbol_prop_choro_tooltip"),
            shiny::tags$b("symbol")
          )
        ),
        choices = c("circle", "square"),
        width = "100%",
        selectize = FALSE
      ),
      customNumericInput(
        ns("inches_prop_choro"),
        bslib::tooltip(
          i18n$t("Size of biggest symbol"),
          shiny::span(
            id = ns("inches_prop_choro_tooltip"),
            shiny::tags$b("inches")
          )
        ),
        value = arg_default(mapsf::mf_prop_choro, "inches"),
        min = 0,
        max = 1,
        step = 0.01,
        width = "100%"
      )
    ),
    # Choro part: palette and classification
    shiny::tags$div(
      class = "d-flex gap-4 align-items-center w-100 checkbox-no-margin",
      shiny::selectInput(
        ns("pal_prop_choro"),
        bslib::tooltip(
          i18n$t("Palette"),
          shiny::span(id = ns("pal_prop_choro_tooltip"), shiny::tags$b("pal"))
        ),
        choices = grDevices::hcl.pals("sequential"),
        width = "100%",
        selectize = FALSE
      ),
      shiny::checkboxInput(
        ns("rev_prop_choro"),
        bslib::tooltip(
          i18n$t("Reverse palette"),
          shiny::span(
            id = ns("rev_prop_choro_tooltip"),
            shiny::tags$b("rev")
          )
        ),
        value = FALSE,
        width = "100%"
      )
    ),
    shiny::tags$div(
      class = "d-flex gap-4 align-items-center w-100",
      shiny::selectInput(
        ns("breaks_prop_choro"),
        bslib::tooltip(
          i18n$t("Classification"),
          shiny::span(
            id = ns("breaks_prop_choro_tooltip"),
            shiny::tags$b("breaks")
          )
        ),
        choices = classification_methods,
        selected = arg_default(mapsf::mf_prop_choro, "breaks"),
        width = "100%",
        selectize = FALSE
      ),
      shiny::tags$div(
        class = "d-flex flex-row w-100",
        shiny::conditionalPanel(
          condition = sprintf(
            "!(['q6', 'Q6', 'msd'].includes(input['%s']))",
            ns("breaks_prop_choro")
          ),
          style = "width: 90%",
          customNumericInput(
            ns("k_prop_choro"),
            bslib::tooltip(
              i18n$t("Number of classes"),
              shiny::span(
                id = ns("nbreaks_prop_choro_tooltip"),
                shiny::tags$b("nbreaks")
              )
            ),
            value = 5,
            min = 2,
            max = 9,
            width = "100%"
          )
        ),
        shiny::actionLink(
          inputId = ns("classes_modal_prop_choro"),
          label = NULL,
          icon = phosphoricons::ph("chart-bar"),
          style = "width: 10%; padding-top: 32px; padding-left: 5px;"
        )
      )
    ),
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] == true", ns("has_na")),
      colourpicker::colourInput(
        inputId = ns("col_na_prop_choro"),
        label = bslib::tooltip(
          i18n$t("Color for missing values"),
          shiny::span(
            id = ns("col_na_prop_choro_tooltip"),
            shiny::tags$b("col_na")
          )
        ),
        value = col2hex(arg_default(mapsf::mf_prop_choro, "col_na")),
        allowTransparent = TRUE,
        width = "100%"
      ),
    ),
    shiny::tags$div(
      class = "d-flex gap-4 align-items-center w-100",
      customNumericInput(
        ns("alpha_prop_choro"),
        bslib::tooltip(
          i18n$t("Fill opacity"),
          shiny::span(
            id = ns("alpha_prop_choro_tooltip"),
            shiny::tags$b("alpha")
          )
        ),
        value = 1,
        min = 0,
        max = 1,
        step = 0.1,
        width = "100%"
      ),
      customNumericInput(
        ns("lwd_prop_choro"),
        bslib::tooltip(
          i18n$t("Line width"),
          shiny::span(id = ns("lwd_prop_choro_tooltip"), shiny::tags$b("lwd"))
        ),
        value = 0.7,
        min = 0,
        step = 0.1,
        width = "100%"
      )
    ),
    toggle_color_ui(
      ns("prop_choro_border_col"),
      bslib::tooltip(
        i18n$t("Custom border color"),
        shiny::span(
          id = ns("border_prop_choro_tooltip"),
          shiny::tags$b("border")
        )
      ),
      direction = "up"
    )
  )
}

options_prop_choro_legend_ui <- function(ns, i18n) {
  shiny::tagList(
    shiny::tags$div(
      class = "d-flex gap-4 align-items-center w-100",
      shiny::textInput(
        ns("leg_title1_prop_choro"),
        bslib::tooltip(
          i18n$t("Title variable 1 (size)"),
          shiny::span(
            id = ns("leg_title1_prop_choro_tooltip"),
            shiny::tags$b("leg_title")
          )
        ),
        value = "",
        width = "100%",
        placeholder = i18n$t("Leave empty for default title")
      ),
      shiny::textInput(
        ns("leg_title2_prop_choro"),
        bslib::tooltip(
          i18n$t("Title variable 2 (color)"),
          shiny::span(
            id = ns("leg_title2_prop_choro_tooltip"),
            shiny::tags$b("leg_title")
          )
        ),
        value = "",
        width = "100%",
        placeholder = i18n$t("Leave empty for default title")
      )
    ),
    shiny::tags$div(
      class = "d-flex gap-4 align-items-center w-100",
      customNumericInput(
        ns("leg_val_rnd1_prop_choro"),
        bslib::tooltip(
          i18n$t("Values rounding"),
          shiny::span(
            id = ns("leg_val_rnd1_prop_choro_tooltip"),
            shiny::tags$b("leg_val_rnd")
          )
        ),
        value = arg_default(mapsf::mf_prop_choro, "leg_val_rnd")[1],
        min = -5,
        max = 5,
        step = 1,
        width = "100%"
      ),
      customNumericInput(
        ns("leg_val_rnd2_prop_choro"),
        bslib::tooltip(
          i18n$t("Values rounding"),
          shiny::span(
            id = ns("leg_val_rnd2_prop_choro_tooltip"),
            shiny::tags$b("leg_val_rnd")
          )
        ),
        value = arg_default(mapsf::mf_prop_choro, "leg_val_rnd")[2],
        min = -5,
        max = 5,
        step = 1,
        width = "100%"
      )
    ),
    shiny::selectInput(
      ns("leg_pos_prop_choro"),
      bslib::tooltip(
        i18n$t("Position"),
        shiny::span(
          id = ns("leg_pos_prop_choro_tooltip"),
          shiny::tags$b("leg_pos")
        )
      ),
      width = "100%",
      choices = legend_positions,
      selectize = FALSE
    ),
    shiny::tags$div(
      class = "d-flex gap-4 align-items-center w-100",
      shiny::textInput(
        ns("leg_val_dec_prop_choro"),
        bslib::tooltip(
          i18n$t("Decimal separator"),
          shiny::span(
            id = ns("leg_val_dec_prop_choro_tooltip"),
            shiny::tags$b("leg_val_dec")
          )
        ),
        width = "100%",
        value = arg_default(mapsf::mf_prop_choro, "leg_val_dec")
      ),
      shiny::textInput(
        ns("leg_val_big_prop_choro"),
        bslib::tooltip(
          i18n$t("Thousands separator"),
          shiny::span(
            id = ns("leg_val_big_prop_choro_tooltip"),
            shiny::tags$b("leg_val_big")
          )
        ),
        width = "100%",
        value = arg_default(mapsf::mf_prop_choro, "leg_val_big")
      )
    ),
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] == true", ns("has_na")),
      shiny::textInput(
        ns("leg_no_data_prop_choro"),
        bslib::tooltip(
          i18n$t("Label for missing values"),
          shiny::span(
            id = ns("leg_no_data_prop_choro_tooltip"),
            shiny::tags$b("leg_no_data")
          )
        ),
        width = "100%",
        value = arg_default(mapsf::mf_prop_choro, "leg_no_data")
      )
    ),
    shiny::checkboxInput(
      ns("leg_frame_prop_choro"),
      bslib::tooltip(
        i18n$t("Add a frame"),
        shiny::span(
          id = ns("leg_frame_prop_choro_tooltip"),
          shiny::tags$b("leg_frame")
        )
      ),
      value = arg_default(mapsf::mf_prop_choro, "leg_frame")[1],
      width = "100%"
    )
  )
}

options_prop_typo_ui <- function(ns, i18n) {
  shiny::tagList(
    # Prop part: symbol type
    shiny::tags$div(
      class = "d-flex gap-4 align-items-center w-100",
      shiny::selectInput(
        ns("type_symbol_prop_typo"),
        bslib::tooltip(
          i18n$t("Symbol type"),
          shiny::span(
            id = ns("symbol_prop_typo_tooltip"),
            shiny::tags$b("symbol")
          )
        ),
        choices = c("circle", "square"),
        width = "100%",
        selectize = FALSE
      ),
      customNumericInput(
        ns("inches_prop_typo"),
        bslib::tooltip(
          i18n$t("Size of biggest symbol"),
          shiny::span(
            id = ns("inches_prop_typo_tooltip"),
            shiny::tags$b("inches")
          )
        ),
        value = arg_default(mapsf::mf_prop_typo, "inches"),
        min = 0,
        max = 1,
        step = 0.01,
        width = "100%"
      )
    ),
    # Typo part: palette
    shiny::tags$div(
      class = "d-flex gap-4 align-items-center w-100 checkbox-no-margin",
      shiny::selectInput(
        ns("pal_prop_typo"),
        bslib::tooltip(
          i18n$t("Palette"),
          shiny::span(id = ns("pal_prop_typo_tooltip"), shiny::tags$b("pal"))
        ),
        choices = grDevices::hcl.pals("qualitative"),
        width = "100%",
        selectize = FALSE
      ),
      shiny::checkboxInput(
        ns("rev_prop_typo"),
        bslib::tooltip(
          i18n$t("Reverse palette"),
          shiny::span(
            id = ns("rev_prop_typo_tooltip"),
            shiny::tags$b("rev")
          )
        ),
        value = FALSE,
        width = "100%"
      )
    ),
    shiny::tags$div(
      class = "d-flex gap-4 align-items-center w-100",
      customNumericInput(
        ns("alpha_prop_typo"),
        bslib::tooltip(
          i18n$t("Fill opacity"),
          shiny::span(
            id = ns("alpha_prop_typo_tooltip"),
            shiny::tags$b("alpha")
          )
        ),
        value = 1,
        min = 0,
        max = 1,
        step = 0.1,
        width = "100%"
      ),
      customNumericInput(
        ns("lwd_prop_typo"),
        bslib::tooltip(
          i18n$t("Line width"),
          shiny::span(id = ns("lwd_prop_typo_tooltip"), shiny::tags$b("lwd"))
        ),
        value = 0.7,
        min = 0,
        step = 0.1,
        width = "100%"
      )
    ),
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] == true", ns("has_na")),
      colourpicker::colourInput(
        inputId = ns("col_na_prop_typo"),
        label = bslib::tooltip(
          i18n$t("Color for missing values"),
          shiny::span(
            id = ns("col_na_prop_typo_tooltip"),
            shiny::tags$b("col_na")
          )
        ),
        value = col2hex(arg_default(mapsf::mf_prop_typo, "col_na")),
        allowTransparent = TRUE,
        width = "100%"
      ),
    ),
    toggle_color_ui(
      ns("prop_typo_border_col"),
      bslib::tooltip(
        i18n$t("Custom border color"),
        shiny::span(
          id = ns("border_prop_typo_tooltip"),
          shiny::tags$b("border")
        )
      ),
      direction = "up"
    )
  )
}

options_prop_typo_legend_ui <- function(ns, i18n) {
  shiny::tagList(
    shiny::tags$div(
      class = "d-flex gap-4 align-items-center w-100",
      shiny::textInput(
        ns("leg_title1_prop_typo"),
        bslib::tooltip(
          i18n$t("Title variable 1 (size)"),
          shiny::span(
            id = ns("leg_title1_prop_typo_tooltip"),
            shiny::tags$b("leg_title")
          )
        ),
        value = "",
        width = "100%",
        placeholder = i18n$t("Leave empty for default title")
      ),
      shiny::textInput(
        ns("leg_title2_prop_typo"),
        bslib::tooltip(
          i18n$t("Title variable 2 (color)"),
          shiny::span(
            id = ns("leg_title2_prop_typo_tooltip"),
            shiny::tags$b("leg_title")
          )
        ),
        value = "",
        width = "100%",
        placeholder = i18n$t("Leave empty for default title")
      )
    ),
    shiny::selectInput(
      ns("leg_pos_prop_typo"),
      bslib::tooltip(
        i18n$t("Position"),
        shiny::span(
          id = ns("leg_pos_prop_typo_tooltip"),
          shiny::tags$b("leg_pos")
        )
      ),
      width = "100%",
      choices = legend_positions,
      selectize = FALSE
    ),
    shiny::tags$div(
      class = "d-flex gap-4 align-items-center w-100",
      shiny::textInput(
        ns("leg_val_dec_prop_typo"),
        bslib::tooltip(
          i18n$t("Decimal separator"),
          shiny::span(
            id = ns("leg_val_dec_prop_typo_tooltip"),
            shiny::tags$b("leg_val_dec")
          )
        ),
        width = "100%",
        value = arg_default(mapsf::mf_prop_typo, "leg_val_dec")
      ),
      shiny::textInput(
        ns("leg_val_big_prop_typo"),
        bslib::tooltip(
          i18n$t("Thousands separator"),
          shiny::span(
            id = ns("leg_val_big_prop_typo_tooltip"),
            shiny::tags$b("leg_val_big")
          )
        ),
        width = "100%",
        value = arg_default(mapsf::mf_prop_typo, "leg_val_big")
      )
    ),
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] == true", ns("has_na")),
      shiny::textInput(
        ns("leg_no_data_prop_typo"),
        bslib::tooltip(
          i18n$t("Label for missing values"),
          shiny::span(
            id = ns("leg_no_data_prop_typo_tooltip"),
            shiny::tags$b("leg_no_data")
          )
        ),
        width = "100%",
        value = arg_default(mapsf::mf_prop_typo, "leg_no_data")
      )
    ),
    shiny::checkboxInput(
      ns("leg_frame_prop_typo"),
      bslib::tooltip(
        i18n$t("Add a frame"),
        shiny::span(
          id = ns("leg_frame_prop_typo_tooltip"),
          shiny::tags$b("leg_frame")
        )
      ),
      value = arg_default(mapsf::mf_prop_typo, "leg_frame")[1],
      width = "100%"
    )
  )
}

options_symb_choro_ui <- function(ns, i18n) {
  shiny::tagList(
    # Symb part: symbol types (one per modality)
    shiny::selectInput(
      ns("pch_symb_choro"),
      bslib::tooltip(
        i18n$t("Symbol type"),
        shiny::span(id = ns("pch_symb_choro_tooltip"), shiny::tags$b("pch"))
      ),
      width = "100%",
      choices = prepare_pch_types(i18n),
      selected = NULL,
      multiple = TRUE,
      selectize = FALSE
    ),
    # Choro part: palette and classification
    shiny::tags$div(
      class = "d-flex gap-4 align-items-center w-100 checkbox-no-margin",
      shiny::selectInput(
        ns("pal_symb_choro"),
        bslib::tooltip(
          i18n$t("Palette"),
          shiny::span(id = ns("pal_symb_choro_tooltip"), shiny::tags$b("pal"))
        ),
        choices = grDevices::hcl.pals("sequential"),
        width = "100%",
        selectize = FALSE
      ),
      shiny::checkboxInput(
        ns("rev_symb_choro"),
        bslib::tooltip(
          i18n$t("Reverse palette"),
          shiny::span(
            id = ns("rev_symb_choro_tooltip"),
            shiny::tags$b("rev")
          )
        ),
        value = FALSE,
        width = "100%"
      )
    ),
    shiny::tags$div(
      class = "d-flex gap-4 align-items-center w-100",
      shiny::selectInput(
        ns("breaks_symb_choro"),
        bslib::tooltip(
          i18n$t("Classification"),
          shiny::span(
            id = ns("breaks_symb_choro_tooltip"),
            shiny::tags$b("breaks")
          )
        ),
        choices = classification_methods,
        width = "100%",
        selectize = FALSE
      ),
      shiny::tags$div(
        class = "d-flex flex-row w-100",
        shiny::conditionalPanel(
          condition = sprintf(
            "!(['q6', 'Q6', 'msd'].includes(input['%s']))",
            ns("breaks_symb_choro")
          ),
          style = "width: 90%",
          customNumericInput(
            ns("k_symb_choro"),
            bslib::tooltip(
              i18n$t("Number of classes"),
              shiny::span(
                id = ns("nbreaks_symb_choro_tooltip"),
                shiny::tags$b("nbreaks")
              )
            ),
            value = 5,
            min = 2,
            max = 9,
            width = "100%"
          )
        ),
        shiny::actionLink(
          inputId = ns("classes_modal_symb_choro"),
          label = NULL,
          icon = phosphoricons::ph("chart-bar"),
          style = "width: 10%; padding-top: 32px; padding-left: 5px;"
        )
      )
    ),
    shiny::tags$div(
      class = "d-flex gap-4 align-items-center w-100",
      customNumericInput(
        ns("alpha_symb_choro"),
        bslib::tooltip(
          i18n$t("Fill opacity"),
          shiny::span(
            id = ns("alpha_symb_choro_tooltip"),
            shiny::tags$b("alpha")
          )
        ),
        value = 1,
        min = 0,
        max = 1,
        step = 0.1,
        width = "100%"
      ),
      customNumericInput(
        ns("lwd_symb_choro"),
        bslib::tooltip(
          i18n$t("Line width"),
          shiny::span(id = ns("lwd_symb_choro_tooltip"), shiny::tags$b("lwd"))
        ),
        value = arg_default(mapsf::mf_symb_choro, "lwd"),
        min = 0,
        step = 0.1,
        width = "100%"
      )
    ),
    toggle_color_ui(
      ns("symb_choro_border_col"),
      bslib::tooltip(
        i18n$t("Custom border color"),
        shiny::span(
          id = ns("border_symb_choro_tooltip"),
          shiny::tags$b("border")
        )
      ),
      direction = "up"
    )
  )
}

options_symb_choro_legend_ui <- function(ns, i18n) {
  shiny::tagList(
    shiny::tags$div(
      class = "d-flex gap-4 align-items-center w-100",
      shiny::textInput(
        ns("leg_title1_symb_choro"),
        bslib::tooltip(
          i18n$t("Title variable 1 (symbol)"),
          shiny::span(
            id = ns("leg_title1_symb_choro_tooltip"),
            shiny::tags$b("leg_title")
          )
        ),
        value = "",
        width = "100%",
        placeholder = i18n$t("Leave empty for default title")
      ),
      shiny::textInput(
        ns("leg_title2_symb_choro"),
        bslib::tooltip(
          i18n$t("Title variable 2 (color)"),
          shiny::span(
            id = ns("leg_title2_symb_choro_tooltip"),
            shiny::tags$b("leg_title")
          )
        ),
        value = "",
        width = "100%",
        placeholder = i18n$t("Leave empty for default title")
      )
    ),
    shiny::selectInput(
      ns("leg_pos_symb_choro"),
      bslib::tooltip(
        i18n$t("Position"),
        shiny::span(
          id = ns("leg_pos_symb_choro_tooltip"),
          shiny::tags$b("leg_pos")
        )
      ),
      width = "100%",
      choices = legend_positions,
      selectize = FALSE
    ),
    customNumericInput(
      ns("leg_val_rnd_symb_choro"),
      bslib::tooltip(
        i18n$t("Values rounding"),
        shiny::span(
          id = ns("leg_val_rnd_symb_choro_tooltip"),
          shiny::tags$b("leg_val_rnd")
        )
      ),
      value = 2,
      min = -5,
      max = 5,
      step = 1,
      width = "100%"
    ),
    shiny::tags$div(
      class = "d-flex gap-4 align-items-center w-100",
      shiny::textInput(
        ns("leg_val_dec_symb_choro"),
        bslib::tooltip(
          i18n$t("Decimal separator"),
          shiny::span(
            id = ns("leg_val_dec_symb_choro_tooltip"),
            shiny::tags$b("leg_val_dec")
          )
        ),
        width = "100%",
        value = arg_default(mapsf::mf_symb_choro, "leg_val_dec")
      ),
      shiny::textInput(
        ns("leg_val_big_symb_choro"),
        bslib::tooltip(
          i18n$t("Thousands separator"),
          shiny::span(
            id = ns("leg_val_big_symb_choro_tooltip"),
            shiny::tags$b("leg_val_big")
          )
        ),
        width = "100%",
        value = arg_default(mapsf::mf_symb_choro, "leg_val_big")
      )
    ),
    shiny::checkboxInput(
      ns("leg_frame_symb_choro"),
      bslib::tooltip(
        i18n$t("Add a frame"),
        shiny::span(
          id = ns("leg_frame_symb_choro_tooltip"),
          shiny::tags$b("leg_frame")
        )
      ),
      value = arg_default(mapsf::mf_symb_choro, "leg_frame")[1],
      width = "100%"
    )
  )
}

options_label_ui <- function(ns, i18n) {
  return(
    shiny::tagList(
      customNumericInput(
        ns("cex_label"),
        bslib::tooltip(
          i18n$t("Size"),
          shiny::span(id = ns("cex_label_tooltip"), shiny::tags$b("cex"))
        ),
        value = arg_default(mapsf::mf_label, "cex"),
        min = 0,
        max = 100,
        step = 0.1,
        width = "100%"
      ),
      toggle_color_ui(
        ns("col_label"),
        bslib::tooltip(
          i18n$t("Custom color"),
          shiny::span(id = ns("col_label_tooltip"), shiny::tags$b("col"))
        ),
        direction = "up"
      ),
      shiny::checkboxInput(
        ns('overlap_label'),
        bslib::tooltip(
          i18n$t("Allow labels to overlap"),
          shiny::span(
            id = ns("overlap_label_tooltip"),
            shiny::tags$b("overlap")
          )
        ),
        value = arg_default(mapsf::mf_label, "overlap"),
        width = "100%"
      ),
    )
  )
}

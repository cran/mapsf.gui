description_text <- function(i18n) {
  return(shiny::markdown(i18n$t(
    "Text elements can be added to the map using **mf_text()**.\n\nThe content of the text can include line breaks using `\\n` for better formatting.\n\n<a href='https://riatelab.github.io/mapsf/reference/mf_text.html' target='_blank'>&#x2197; Reference documentation</a>"
  )))
}

text_initial_pos_choices <- c(
  "center",
  "topleft",
  "top",
  "topright",
  "right",
  "bottomright",
  "bottom",
  "bottomleft",
  "left"
)

panel_text_ui <- function(ns, i18n) {
  return(
    shiny::tagList(
      shiny::tags$div(
        callout_info_block("text-info", "mf_text", description_text(i18n)),
        shiny::actionButton(
          ns("text_add"),
          i18n$t("Add a text element"),
          icon = shiny::icon("plus"),
          class = "btn-sm btn-primary mb-2"
        ),
        shiny::uiOutput(ns("text_list"))
      )
    )
  )
}

# Helper to build the UI for a single text item (collapsed card)
text_item_ui <- function(ns, item, i18n, expanded = FALSE) {
  item_id <- item$id
  label <- if (!is.null(item$txt) && nchar(item$txt) > 0) {
    substr(gsub("\n", " ", item$txt), 1, 40)
  } else {
    i18n$t("(empty)")
  }

  shiny::tags$div(
    class = "card mb-2",
    `data-text-id` = item_id,
    shiny::tags$div(
      class = "card-header d-flex align-items-center justify-content-between py-1 px-2",
      shiny::tags$span(
        id = ns(paste0("text_label_", item_id)),
        class = "text-truncate me-2",
        style = "font-size:0.85em; max-width:180px;",
        shiny::icon("font"),
        " ",
        label
      ),
      shiny::tags$div(
        class = "d-flex gap-1",
        shiny::actionButton(
          ns(paste0("text_toggle_", item_id)),
          label = NULL,
          # icon = if (expanded) shiny::icon("chevron-up") else shiny::icon("chevron-down"),
          icon = if (expanded) {
            phosphoricons::ph("caret-up", weight = "bold")
          } else {
            phosphoricons::ph("caret-down", weight = "bold")
          },
          class = "btn btn-xs btn-outline-secondary py-0 px-1",
          style = "margin: 0 2px 2px 0; width: 2.2em;"
        ),
        shiny::actionButton(
          ns(paste0("text_delete_", item_id)),
          label = NULL,
          # icon = shiny::icon("trash"),
          icon = phosphoricons::ph("trash", weight = "fill"),
          class = "btn btn-xs btn-outline-danger py-0 px-1",
          style = "margin: 0 2px 2px 0; width: 2.2em;"
        )
      )
    ),
    shiny::tags$div(
      id = ns(paste0("text_body_", item_id)),
      class = if (expanded) {
        "card-body py-2 px-2"
      } else {
        "card-body py-2 px-2 d-none"
      },
      shiny::tags$div(
        class = "input-group mb-3",
        shiny::tags$input(
          type = "text",
          class = "form-control",
          id = ns(paste0("text_x_", item_id)),
          value = item$x %||% "",
          placeholder = i18n$t("Click on the locate button"),
          disabled = "disabled"
        ),
        shiny::actionButton(
          ns(paste0("text_x_locate_", item_id)),
          phosphoricons::ph("crosshair", weight = "bold"),
          class = "btn btn-secondary",
          style = "margin-left: -2px; box-shadow: none;",
          title = i18n$t("Click here, then on the map")
        ),
      ),
      # Only display other options once the text has coordinates
      # (i.e., has been placed on the map)
      shiny::conditionalPanel(
        condition = sprintf(
          "document.getElementById('%s').value !== ''",
          ns(paste0("text_x_", item_id))
        ),
        ns = ns,
        shiny::textInput(
          ns(paste0("text_txt_", item_id)),
          bslib::tooltip(
            i18n$t("Content"),
            shiny::span(
              id = ns(paste0("text_txt_", item_id, "_tooltip")),
              shiny::tags$b("txt"),
              paste0(' = "', gsub("\n", "\\\\n", item$txt %||% ""), '"')
            )
          ),
          value = gsub("\n", "\\\\n", item$txt %||% ""),
          width = "100%"
        ),
        shiny::tags$div(
          id = ns(paste0("text_align_panel_", item_id)),
          style = if (
            length(i <- grep("\\n", item$txt %||% "", fixed = TRUE)) > 0
          ) {
            NULL
          } else {
            "display:none;"
          },
          # Alignment options are only proposed if the content contains line breaks,
          # otherwise they are not relevant
          shiny::selectInput(
            ns(paste0("text_align_", item_id)),
            bslib::tooltip(
              i18n$t("Alignment mode"),
              shiny::span(
                id = ns(paste0("text_align_", item_id, "_tooltip")),
                shiny::tags$b("align"),
                paste0(' = "', item$align %||% "center", '"')
              )
            ),
            choices = c("left", "center", "right"),
            selected = item$align %||% "center",
            selectize = FALSE,
            width = "100%"
          )
        ),
        toggle_color_ui(
          ns(paste0("text_col_", item_id)),
          bslib::tooltip(
            i18n$t("Custom color"),
            shiny::span(
              id = ns(paste0("text_col_", item_id, "_tooltip")),
              shiny::tags$b("col"),
              ' = "#000000"'
            )
          ),
          direction = "up"
        ),
        customNumericInput(
          ns(paste0("text_cex_", item_id)),
          bslib::tooltip(
            i18n$t("Text size"),
            shiny::span(
              id = ns(paste0("text_cex_", item_id, "_tooltip")),
              shiny::tags$b("cex"),
              paste0(' = ', item$cex %||% 0.8)
            )
          ),
          value = item$cex %||% 0.8,
          min = 0.1,
          max = 5,
          step = 0.1,
          width = "100%"
        ),
        shiny::selectInput(
          ns(paste0("text_pos_", item_id)),
          bslib::tooltip(
            i18n$t("Position relative to coordinates"),
            shiny::span(
              id = ns(paste0("text_pos_", item_id, "_tooltip")),
              shiny::tags$b("pos"),
              paste0(' = "', item$pos %||% "center", '"')
            )
          ),
          choices = text_initial_pos_choices,
          selected = item$pos %||% "center",
          selectize = FALSE,
          width = "100%"
        ),
        shiny::tags$div(
          id = ns(paste0("text_pos_panel_", item_id)),
          style = if (is.null(item$pos) || item$pos == "center") {
            "display:none;"
          } else {
            NULL
          },
          # Only display offset and line type of the line if the text has a position different than center
          customNumericInput(
            ns(paste0("text_offset_", item_id)),
            bslib::tooltip(
              i18n$t("Offset"),
              shiny::span(
                id = ns(paste0("text_offset_", item_id, "_tooltip")),
                shiny::tags$b("offset")
              )
            ),
            value = item$offset %||% 0,
            min = 0,
            max = 40,
            step = 1,
            width = "100%"
          ),
          shiny::selectInput(
            ns(paste0("text_line_type_", item_id)),
            bslib::tooltip(
              i18n$t("Line type"),
              shiny::span(
                id = ns(paste0("text_line_type_", item_id, "_tooltip")),
                shiny::tags$b("lty")
              )
            ),
            choices = prepare_text_line_type(i18n),
            selected = item$line %||% 0,
            selectize = FALSE,
            width = "100%"
          )
        )
      )
    )
  )
}

panel_text_server <- function(
  id,
  parent_ns,
  state,
  prefill_trigger = shiny::reactive(0),
  map_click,
  i18n
) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # IDs of items currently inserted in the DOM
    inserted_ids <- character(0)

    # Static container: rendered once per panel open (prefill_trigger dependency),
    # then items are managed via insertUI/removeUI
    output$text_list <- shiny::renderUI({
      prefill_trigger()
      inserted_ids <<- character(0)
      # Capture reactive values inside the reactive context
      # Use isolate() for state$texts so that mutations from observers (txt, pos,
      # x, col, etc.) do NOT re-trigger this renderUI - items are managed via
      # insertUI/removeUI, not by re-rendering the whole list.
      texts <- shiny::isolate(state$texts %||% list())
      empty_msg <- shiny::tags$p(
        id = ns("text_empty_msg"),
        class = "text-muted fst-italic",
        style = "font-size:0.85em;",
        i18n$t("No text element yet.")
      )
      session$onFlushed(
        function() {
          if (length(texts) == 0) {
            shiny::insertUI(
              selector = paste0("#", ns("text_list_container")),
              where = "beforeEnd",
              ui = empty_msg,
              immediate = TRUE
            )
          } else {
            hide_empty_msg()
            for (item in texts) {
              insert_item_ui(item, expanded = FALSE)
              register_item_observers(item$id)
              col_mod <- color_modules[[item$id]]
              # if (!is.null(col_mod)) {
              #   col_mod$set_color(item$col_txt)
              # }
              col_mod$set_color(item$col_txt)
            }
          }
        },
        once = TRUE
      )
      shiny::tags$div(id = ns("text_list_container"))
    })

    insert_item_ui <- function(item, expanded = FALSE) {
      if (item$id %in% inserted_ids) {
        return()
      }

      # Evaluate UI eagerly inside isolate() to avoid calling i18n$t() outside
      # a reactive context (insertUI force()-evaluates its ui argument lazily)
      ui <- shiny::isolate(text_item_ui(ns, item, i18n, expanded = expanded))
      shiny::insertUI(
        selector = paste0("#", ns("text_list_container")),
        where = "beforeEnd",
        ui = ui,
        immediate = TRUE
      )
      inserted_ids <<- c(inserted_ids, item$id)
    }

    show_empty_msg <- function() {
      shiny::insertUI(
        selector = paste0("#", ns("text_list_container")),
        where = "beforeEnd",
        ui = shiny::isolate(shiny::tags$p(
          id = ns("text_empty_msg"),
          class = "text-muted fst-italic",
          style = "font-size:0.85em;",
          i18n$t("No text element yet.")
        )),
        immediate = TRUE
      )
    }

    hide_empty_msg <- function() {
      shiny::removeUI(
        selector = paste0("#", ns("text_empty_msg")),
        immediate = TRUE
      )
    }

    # Observer factory, registers observers for a given item_id at most once
    item_observers <- list()
    color_modules <- list()

    register_item_observers <- function(item_id) {
      if (item_id %in% names(item_observers)) {
        return()
      }

      obs_list <- list()

      # Tooltip update functions for this item
      update_txt_tooltip <- function(value) {
        txt_display <- gsub("\n", "\\\\n", value)
        update_tooltip(
          ns,
          "text",
          paste0("txt_", item_id),
          make_content_tooltip(txt_display, quote = TRUE)
        )
      }

      update_align_tooltip <- function(value) {
        is_default <- value == arg_default(mapsf::mf_text, "align")
        tv <- make_content_tooltip(value, is_default, quote = TRUE)
        update_tooltip(ns, "text", paste0("align_", item_id), tv, cpn = "align")
      }

      update_col_tooltip <- function(value) {
        is_default <- is.null(value)
        tv <- if (is_default) {
          get_theme_value(state$theme$x, "highlight")
        } else {
          value
        }
        tv <- make_content_tooltip(tv, is_default, quote = TRUE)
        update_tooltip(ns, "text", paste0("col_", item_id), tv, cpn = "col")
      }

      update_cex_tooltip <- function(value) {
        if (is.na(value)) {
          update_tooltip(ns, "text", paste0("cex_", item_id), NULL, cpn = "cex")
          return()
        }
        is_default <- value == arg_default(mapsf::mf_text, "cex")
        tv <- make_content_tooltip(value, is_default)
        update_tooltip(ns, "text", paste0("cex_", item_id), tv, cpn = "cex")
      }

      update_pos_tooltip <- function(value) {
        is_default <- value == arg_default(mapsf::mf_text, "pos")
        tv <- make_content_tooltip(value, is_default, quote = TRUE)
        update_tooltip(ns, "text", paste0("pos_", item_id), tv, cpn = "pos")
      }

      update_offset_tooltip <- function(value) {
        if (is.na(value)) {
          update_tooltip(
            ns,
            "text",
            paste0("offset_", item_id),
            NULL,
            cpn = "offset"
          )
          return()
        }
        is_default <- value == arg_default(mapsf::mf_text, "offset")
        tv <- make_content_tooltip(value, is_default)
        update_tooltip(
          ns,
          "text",
          paste0("offset_", item_id),
          tv,
          cpn = "offset"
        )
      }

      update_line_type_tooltip <- function(value) {
        tv <- make_content_tooltip(value)
        update_tooltip(
          ns,
          "text",
          paste0("line_type_", item_id),
          tv,
          cpn = "lty"
        )
      }

      obs_list$toggle <- shiny::observeEvent(
        input[[paste0("text_toggle_", item_id)]],
        {
          shinyjs::toggleClass(
            id = paste0("text_body_", item_id),
            class = "d-none",
            asis = FALSE
          )
          # Flip the chevron icon
          shinyjs::runjs(sprintf(
            "
          (function() {
            var btn = document.getElementById('%s');
            var icon = btn.querySelector('i');
            if (icon.classList.contains('fa-chevron-down')) {
              icon.classList.replace('fa-chevron-down', 'fa-chevron-up');
            } else {
              icon.classList.replace('fa-chevron-up', 'fa-chevron-down');
            }
          })();
        ",
            ns(paste0("text_toggle_", item_id))
          ))
        },
        ignoreInit = TRUE
      )

      obs_list$delete <- shiny::observeEvent(
        input[[paste0("text_delete_", item_id)]],
        {
          shiny::removeUI(
            selector = paste0("[data-text-id='", item_id, "']"),
            immediate = TRUE
          )
          inserted_ids <<- setdiff(inserted_ids, item_id)
          state$texts <- state$texts[
            !vapply(state$texts, function(x) x$id == item_id, logical(1))
          ]
          if (length(state$texts) == 0) show_empty_msg()
        },
        ignoreInit = TRUE
      )

      obs_list$x <- shiny::observeEvent(
        input[[paste0("text_x_", item_id)]],
        {
          texts <- state$texts
          idx <- which(vapply(texts, function(x) x$id == item_id, logical(1)))
          if (length(idx) == 1) {
            texts[[idx]]$x <- input[[paste0("text_x_", item_id)]]
            state$texts <- texts
          }
        },
        ignoreInit = TRUE
      )

      obs_list$txt <- shiny::observeEvent(
        input[[paste0("text_txt_", item_id)]],
        {
          texts <- state$texts
          idx <- which(vapply(texts, function(x) x$id == item_id, logical(1)))
          if (length(idx) == 1) {
            new_txt <- gsub(
              "\\\\n",
              "\n",
              input[[paste0("text_txt_", item_id)]]
            )
            texts[[idx]]$txt <- new_txt
            state$texts <- texts
            new_label <- if (nchar(new_txt) > 0) {
              substr(gsub("\n", " ", new_txt), 1, 40)
            } else {
              i18n$t("(empty)")
            }
            shinyjs::html(
              id = ns(paste0("text_label_", item_id)),
              html = paste0(
                '<i class="fa fa-font" role="presentation" aria-label="font icon"></i> ',
                new_label
              ),
              asis = TRUE
            )
            update_txt_tooltip(new_txt)
          }
          shinyjs::toggle(
            id = paste0("text_align_panel_", item_id),
            condition = grepl(
              "\\n",
              input[[paste0("text_txt_", item_id)]],
              fixed = TRUE
            )
          )
        },
        ignoreInit = FALSE
      )

      obs_list$pos <- shiny::observeEvent(
        input[[paste0("text_pos_", item_id)]],
        {
          texts <- state$texts
          idx <- which(vapply(texts, function(x) x$id == item_id, logical(1)))
          if (length(idx) == 1) {
            texts[[idx]]$pos <- input[[paste0("text_pos_", item_id)]]
            state$texts <- texts
          }
          shinyjs::toggle(
            id = paste0("text_pos_panel_", item_id),
            condition = input[[paste0("text_pos_", item_id)]] != "center"
          )
          update_pos_tooltip(input[[paste0("text_pos_", item_id)]])
        },
        ignoreInit = FALSE
      )

      # Color module (toggle DOM is never recreated)
      col_mod <- toggle_color_server(paste0("text_col_", item_id))
      color_modules[[item_id]] <<- col_mod

      obs_list$col <- shiny::observeEvent(
        col_mod$value(),
        {
          texts <- state$texts
          idx <- which(vapply(texts, function(x) x$id == item_id, logical(1)))
          if (length(idx) == 1) {
            texts[[idx]]$col_txt <- col_mod$value()
            state$texts <- texts
          }
          update_col_tooltip(col_mod$value())
        },
        ignoreInit = TRUE,
        ignoreNULL = TRUE
      )

      obs_list$col_off <- shiny::observeEvent(
        input[[paste0("text_col_", item_id, "-enabled")]],
        {
          if (!isTRUE(input[[paste0("text_col_", item_id, "-enabled")]])) {
            texts <- state$texts
            idx <- which(vapply(texts, function(x) x$id == item_id, logical(1)))
            if (length(idx) == 1) {
              texts[[idx]]$col_txt <- NULL
              state$texts <- texts
            }
            update_col_tooltip(NULL)
          }
        },
        ignoreInit = TRUE,
        ignoreNULL = TRUE
      )

      obs_list$cex <- shiny::observeEvent(
        input[[paste0("text_cex_", item_id)]],
        {
          texts <- state$texts
          idx <- which(vapply(texts, function(x) x$id == item_id, logical(1)))
          if (length(idx) == 1) {
            texts[[idx]]$cex <- input[[paste0("text_cex_", item_id)]]
            state$texts <- texts
          }
          update_cex_tooltip(input[[paste0("text_cex_", item_id)]])
        },
        ignoreInit = TRUE
      )

      obs_list$align <- shiny::observeEvent(
        input[[paste0("text_align_", item_id)]],
        {
          texts <- state$texts
          idx <- which(vapply(texts, function(x) x$id == item_id, logical(1)))
          if (length(idx) == 1) {
            texts[[idx]]$align <- input[[paste0("text_align_", item_id)]]
            state$texts <- texts
          }
          update_align_tooltip(input[[paste0("text_align_", item_id)]])
        },
        ignoreInit = TRUE
      )

      obs_list$offset <- shiny::observeEvent(
        input[[paste0("text_offset_", item_id)]],
        {
          texts <- state$texts
          idx <- which(vapply(texts, function(x) x$id == item_id, logical(1)))
          if (length(idx) == 1) {
            texts[[idx]]$offset <- as.numeric(input[[paste0(
              "text_offset_",
              item_id
            )]])
            state$texts <- texts
          }
          update_offset_tooltip(input[[paste0("text_offset_", item_id)]])
        },
        ignoreInit = TRUE
      )

      obs_list$line_type <- shiny::observeEvent(
        input[[paste0("text_line_type_", item_id)]],
        {
          texts <- state$texts
          idx <- which(vapply(texts, function(x) x$id == item_id, logical(1)))
          if (length(idx) == 1) {
            texts[[idx]]$line <- as.numeric(input[[paste0(
              "text_line_type_",
              item_id
            )]])
            state$texts <- texts
          }
          update_line_type_tooltip(input[[paste0("text_line_type_", item_id)]])
        },
        ignoreInit = TRUE
      )

      obs_list$locate <- shiny::observeEvent(
        input[[paste0("text_x_locate_", item_id)]],
        {
          shinyjs::runjs(
            "document.getElementById('main').classList.add('cursor-crosshair');"
          )
          bslib::show_toast(
            toast = bslib::toast(
              i18n$t(
                "Please click on the map to set the position of the text element."
              ),
              duration_s = NA,
              id = paste0("notification-text-", item_id),
              type = "info",
              position = "top-center"
            )
          )
          click <- shiny::reactiveVal(NULL)
          click_observer <- shiny::observeEvent(
            map_click(),
            {
              bslib::hide_toast(id = paste0("notification-text-", item_id))
              shinyjs::runjs(
                "document.getElementById('main').classList.remove('cursor-crosshair');"
              )
              click(round(get_coords_in_map_units(map_click(), state), 4))
            },
            ignoreInit = TRUE
          )
          shiny::observeEvent(
            click(),
            {
              if (!is.null(click())) {
                coords <- click()
                new_choice <- paste0("c(", coords[1], ", ", coords[2], ")")
                shiny::updateTextInput(
                  session,
                  paste0("text_x_", item_id),
                  value = new_choice
                )
                click_observer$destroy()
              }
            },
            ignoreInit = TRUE
          )
        },
        ignoreInit = TRUE
      )

      item_observers[[item_id]] <<- obs_list
    }

    # Add a new text item
    shiny::observeEvent(
      input$text_add,
      {
        # Start by collapsing all existing items
        for (existing_id in inserted_ids) {
          shinyjs::addClass(
            id = paste0("text_body_", existing_id),
            class = "d-none",
            asis = FALSE
          )
          # Set all toggle icons to "down" state
          shinyjs::runjs(sprintf(
            "
          (function() {
            var btn = document.getElementById('%s');
            var icon = btn.querySelector('i');
            icon.classList.replace('fa-chevron-up', 'fa-chevron-down');
          })();
        ",
            ns(paste0("text_toggle_", existing_id))
          ))
        }
        new_id <- paste0(
          "txt_",
          format(Sys.time(), "%H%M%S"),
          "_",
          sample.int(1e4, 1)
        )
        new_item <- list(
          id = new_id,
          x = "",
          txt = i18n$t("Enter your text here..."),
          pos = "center"
        )
        state$texts <- c(state$texts, list(new_item))
        hide_empty_msg()
        insert_item_ui(new_item, expanded = TRUE)
        register_item_observers(new_id)
      },
      ignoreInit = TRUE,
      ignoreNULL = TRUE
    )

    return(list())
  })
}

data_manager_ui <- function(id, i18n) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::h4(i18n$t("Available datasets")),
    shiny::uiOutput(ns("data_panel"))
  )
}

data_manager_server <- function(id, data_list_rv, i18n) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Track which dataset the user wants to add to the layer manager
    add_trigger <- shiny::reactiveVal(NULL)

    # Track which dataset the user wants to remove from the data manager
    remove_trigger <- shiny::reactiveVal(NULL)

    # Track which dataset the user wants to visualise the table of
    view_trigger <- shiny::reactiveVal(NULL)

    output$data_panel <- shiny::renderUI({
      dl <- data_list_rv()
      if (length(dl) == 0) {
        return(shiny::tags$p(
          class = "text-muted",
          i18n$t("No imported dataset.")
        ))
      }
      shiny::tags$div(
        class = "data-manager-list",
        lapply(names(dl), function(nm) {
          btn_info_id <- ns(paste0("info_", nm))
          btn_remove_id <- ns(paste0("remove_", nm))
          btn_add_id <- ns(paste0("add_", nm))
          btn_view_id <- ns(paste0("view_", nm))
          shiny::tags$div(
            class = "data-item d-flex justify-content-between align-items-center py-1 px-2 mb-1 border rounded",
            shiny::tags$div(
              style = "width: calc(100% - 110px);",
              shiny::tags$span(nm),
            ),
            shiny::tags$div(
              bslib::tooltip(
                phosphoricons::ph(
                  "info",
                  vertical_align = "middle",
                  weight = "regular",
                  title = NULL
                ),
                paste0(
                  nm,
                  " (",
                  get_geom_type(dl[[nm]]),
                  ", ",
                  nrow(dl[[nm]]),
                  " ",
                  i18n$t("features"),
                  ", ",
                  sf::st_crs(dl[[nm]])$input,
                  ")"
                ),
                id = btn_info_id,
                placement = "auto"
              ),
              shiny::actionLink(
                btn_remove_id,
                label = NULL,
                icon = phosphoricons::ph(
                  "trash",
                  vertical_align = "middle",
                  weight = "regular",
                  title = NULL
                ),
                class = "data-action",
                style = "text-decoration: none;",
                title = i18n$t("Remove dataset")
              ),
              shiny::actionLink(
                btn_view_id,
                label = NULL,
                icon = phosphoricons::ph(
                  "table",
                  vertical_align = "middle",
                  weight = "regular",
                  title = NULL
                ),
                class = "data-action",
                style = "text-decoration: none; color: currentColor;",
                title = i18n$t("Show attribute table")
              ),
              shiny::actionLink(
                btn_add_id,
                label = NULL,
                icon = phosphoricons::ph(
                  "plus-circle",
                  weight = "bold",
                  title = NULL
                ),
                class = "data-action btn btn-sm btn-primary",
                title = i18n$t("Create a layer with this dataset"),
                style = "margin-bottom: 2px;"
              )
            )
          )
        })
      )
    })

    # Observe click on any "add" button
    shiny::observe({
      dl <- data_list_rv()
      shiny::req(length(dl) > 0)
      lapply(names(dl), function(nm) {
        btn_id <- paste0("add_", nm)
        shiny::observeEvent(
          input[[btn_id]],
          {
            add_trigger(
              list(
                name = nm,
                type_geom = get_geom_type(dl[[nm]]),
                ts = Sys.time()
              )
            )
          },
          ignoreInit = TRUE
        )
      })
    })

    # Observe click on any "remove" button
    shiny::observe({
      dl <- data_list_rv()
      shiny::req(length(dl) > 0)
      lapply(names(dl), function(nm) {
        btn_id <- paste0("remove_", nm)
        shiny::observeEvent(
          input[[btn_id]],
          {
            remove_trigger(
              list(
                name = nm,
                ts = Sys.time()
              )
            )
          },
          ignoreInit = TRUE
        )
      })
    })

    # Observe click on any "view" button
    shiny::observe({
      dl <- data_list_rv()
      shiny::req(length(dl) > 0)
      lapply(names(dl), function(nm) {
        btn_id <- paste0("view_", nm)
        shiny::observeEvent(
          input[[btn_id]],
          {
            view_trigger(
              list(
                name = nm,
                ts = Sys.time()
              )
            )
          },
          ignoreInit = TRUE
        )
      })
    })

    # Return the trigger so the server can react to it
    return(
      list(
        add_to_layers = shiny::reactive(add_trigger()),
        remove_from_data = shiny::reactive(remove_trigger()),
        view_table = shiny::reactive(view_trigger())
      )
    )
  })
}

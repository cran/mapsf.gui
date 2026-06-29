layer_manager_ui <- function(id, i18n) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::h4(i18n$t("Map layers")),
    shiny::uiOutput(ns("layer_panel")),
    shiny::uiOutput(ns("layer_panel_info_message"))
  )
}

layer_manager_server <- function(id, state, i18n) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Track which layer the user wants to configure
    configure_trigger <- shiny::reactiveVal(NULL)

    # Track which layer is set as the main layer (used for export$x)
    main_layer_id <- shiny::reactiveVal(NULL)

    # When layers change, ensure main_layer_id still points to a valid layer;
    # if not (e.g. the main layer was deleted), fall back to the first remaining layer.
    # Also, if there is only one layer left, force it as the main layer.
    shiny::observe({
      lyrs <- state$layers
      mid <- main_layer_id()
      ids <- vapply(lyrs, `[[`, character(1), "id")
      if (length(ids) == 1) {
        # Only one layer: it must be the main layer, no choice
        main_layer_id(ids[[1]])
      } else if (!is.null(mid) && !mid %in% ids) {
        main_layer_id(if (length(ids) > 0) ids[[1]] else NULL)
      }
    })

    output$layer_panel <- shiny::renderUI({
      lyrs <- state$layers
      if (length(lyrs) == 0) {
        return(shiny::tags$p(
          class = "text-muted",
          i18n$t("No layers added yet.")
        ))
      }
      mid <- main_layer_id()
      htmltools::tagList(
        shiny::tags$div(
          id = ns("layer-manager"),
          lapply(rev(lyrs), function(layer) {
            shiny::tags$div(
              class = "layer-item",
              `data-rank-id` = layer$id,
              shiny::tags$div(
                shiny::tags$div(
                  class = "layer-name",
                  title = paste0(
                    layer$data_name,
                    " (type = \"",
                    layer$type,
                    "\")"
                  ),
                  shiny::tags$span(
                    style = "vertical-align: sub;",
                    paste0(layer$data_name, " (type = \"", layer$type, "\")")
                  ),
                ),
                shiny::tags$div(
                  shiny::tags$span(
                    class = "d-flex gap-1",
                    shiny::tags$input(
                      id = ns(paste0("set_main_layer_", layer$id)),
                      class = "layer-action--main-checkbox",
                      type = "checkbox",
                      # Reflect current main layer state in the checkbox
                      checked = if (isTRUE(mid == layer$id)) {
                        "checked"
                      } else {
                        NULL
                      },
                      # Disable when this layer is the current main layer (must uncheck via another layer)
                      # or when there is only one layer (it is always the main layer)
                      disabled = if (
                        isTRUE(mid == layer$id) || length(lyrs) == 1
                      ) {
                        "disabled"
                      } else {
                        NULL
                      },
                      title = if (isTRUE(mid == layer$id)) {
                        i18n$t("Current main layer")
                      } else {
                        i18n$t("Set as main layer")
                      },
                      style = "display: none;"
                    ),
                    shiny::actionLink(
                      ns(paste0("fit_extent_", layer$id)),
                      label = NULL,
                      icon = mapsf_zoom_icon(
                        size = "1.2em",
                        vertical_align = "-0.80em"
                      ), # -0.60em for united theme
                      class = "layer-action text-secondary",
                      title = if (isTRUE(mid == layer$id)) {
                        i18n$t("Current main layer")
                      } else {
                        i18n$t("Set as main layer")
                      },
                      style = "margin-left: 0.3em;"
                    ),
                    shiny::actionLink(
                      ns(paste0("delete_", layer$id)),
                      label = NULL,
                      icon = phosphoricons::ph(
                        "trash",
                        vertical_align = "-0.80em",
                        weight = "regular",
                        title = NULL
                      ), # -0.60em for united theme
                      class = "layer-action text-danger",
                      title = i18n$t("Remove layer")
                    ),
                    shiny::actionLink(
                      ns(paste0("configure_", layer$id)),
                      label = NULL,
                      icon = phosphoricons::ph(
                        "gear",
                        weight = "bold",
                        title = NULL
                      ),
                      class = "layer-action btn btn-sm btn-secondary",
                      title = i18n$t("Layer parameters")
                    )
                  )
                )
              )
            )
          })
        ),
        sortable::sortable_js(
          css_id = ns("layer-manager"),
          options = sortable::sortable_options(
            onLoad = sortable::sortable_js_capture_input(
              input_id = ns("order")
            ),
            onUpdate = sortable::sortable_js_capture_input(
              input_id = ns("order")
            )
          )
        )
      )
    })

    # Only display info about reordering when there are actually layers to reorder
    output$layer_panel_info_message <- shiny::renderUI({
      if (length(state$layers) < 1) {
        return(NULL)
      }
      return(shiny::helpText(i18n$t("Drag and drop to reorder.")))
    })

    # Observe configure / delete / main-layer-checkbox buttons
    shiny::observe({
      lyrs <- state$layers
      shiny::req(length(lyrs) > 0)
      lapply(lyrs, function(layer) {
        # Configure button
        shiny::observeEvent(
          input[[paste0("configure_", layer$id)]],
          {
            configure_trigger(list(layer_id = layer$id, ts = Sys.time()))
          },
          ignoreInit = TRUE
        )
        # Delete button
        shiny::observeEvent(
          input[[paste0("delete_", layer$id)]],
          {
            current <- state$layers
            state$layers <- Filter(function(l) l$id != layer$id, current)
          },
          ignoreInit = TRUE
        )
        # Fit extent button (wrapper around main layer checkbox)
        shiny::observeEvent(
          input[[paste0("fit_extent_", layer$id)]],
          {
            # If this layer is not the main layer, set it as main to trigger extent fitting in the map module;
            # if it is already the main layer, unset and re-set it to trigger the same
            if (!isTRUE(main_layer_id() == layer$id)) {
              main_layer_id(layer$id)
            } else {
              main_layer_id(NULL)
              main_layer_id(layer$id)
            }
          },
          ignoreInit = TRUE
        )
        # Main layer checkbox: set this layer as main, or clear if unchecked
        shiny::observeEvent(
          input[[paste0("set_main_layer_", layer$id)]],
          {
            if (isTRUE(input[[paste0("set_main_layer_", layer$id)]])) {
              main_layer_id(layer$id)
            } else if (isTRUE(main_layer_id() == layer$id)) {
              main_layer_id(NULL)
            }
          },
          ignoreInit = TRUE
        )
      })
    })

    # Handle reordering
    shiny::observeEvent(input$order, {
      new_order <- rev(input$order) # sortable gives visual order, we store bottom-to-top
      current <- state$layers
      id_to_layer <- stats::setNames(
        current,
        vapply(current, `[[`, character(1), "id")
      )
      reordered <- lapply(new_order, function(lid) id_to_layer[[lid]])
      reordered <- Filter(Negate(is.null), reordered)
      if (length(reordered) == length(current)) {
        state$layers <- reordered
      }
    })

    return(
      list(
        configure = shiny::reactive(configure_trigger()),
        # Expose the main layer id so server.R can update state$export$x
        main_layer_id = shiny::reactive(main_layer_id()),
        # Setter so server.R can initialise the main layer (e.g. first layer added)
        set_main_layer_id = main_layer_id
      )
    )
  })
}

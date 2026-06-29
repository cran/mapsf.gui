#' Shiny server for mapsf.gui
#' @param data Optional list of sf objects to load at launch
#' @param input,output,session Standard shiny server parameters
#' @param stop_on_close If TRUE, the app will stop when the viewer is closed. Set to FALSE to keep the app running.
#' @param i18n A shiny.i18n translator object for internationalization
#' @noRd
server <- function(data = NULL, input, output, session, stop_on_close, i18n) {
  # Manuel language switcher
  shiny::observeEvent(
    input$lang,
    {
      # We must close the various panels when the language changes (todo: explain why, or fix it)
      panel_visible(FALSE)
      portrayal_panel_visible(FALSE)
      editing_layer_id(NULL)
      update_current_lang(input$lang, session)
    },
    ignoreInit = TRUE
  )

  # Close the app when the session ends
  if (stop_on_close) {
    session$onSessionEnded(function() {
      # If we want to check that there is no other shiny session running before
      # stopping the app, we could do something like this:
      #   if (length(shiny:::.globals$sessions) == 0) { ... }
      # But it seems discouraged to access this internal variable as it might not be future-version-proof,
      # so for now we will just stop the app on session end without checking:
      shiny::stopApp()
    })
  }

  # Detect browser language and set it in the i18n translator
  session$onFlushed(
    function() {
      default_lang <- detect_lang(session, i18n$get_languages())
      update_current_lang(default_lang, session)
    },
    once = TRUE
  )

  # The environment where mapsf functions will be evaluated
  mapsf_env <- new.env(parent = emptyenv())

  # Initialize state
  state <- init_state(mapsf_env)

  # Data store
  # data_list holds all imported sf objects (keyed by name)
  data_list <- shiny::reactiveVal(list())

  # Import modal
  import_modal_server(
    input = input,
    output = output,
    session = session,
    data_list = data_list,
    mapsf_env = mapsf_env,
    state = state,
    i18n = i18n
  )

  # If data is provided at launch, initialize data_list
  if (!is.null(data) && is.list(data)) {
    sf_names <- names(data)[vapply(
      data,
      inherits,
      logical(1),
      "sf",
      USE.NAMES = FALSE
    )]
    if (length(sf_names) == 0) {
      warning("No sf objects found in provided data.")
    } else if (length(sf_names) < length(data)) {
      warning("Some provided objects are not sf and will be ignored.")
    }
    data_list(data[sf_names])
    shiny::isolate({
      state$data_env <- sf_names
    })
    lapply(sf_names, function(nm) assign(nm, data[[nm]], envir = mapsf_env))
  }

  # Data manager module
  dm <- data_manager_server("data", data_list_rv = data_list, i18n = i18n)

  # When user clicks "add to layer manager" in the data manager
  shiny::observeEvent(dm$add_to_layers(), {
    info <- dm$add_to_layers()
    shiny::req(info)
    layer <- new_layer(
      data_name = info$name,
      type_geom = info$type_geom,
      options = list(
        col = "#CCCCCC",
        border = "#333333",
        alpha = NULL,
        lwd = 0.7
      )
    )
    # We apply some other default options based on the geometry type
    if (info$type_geom == "POINT") {
      layer$options$cex <- 1
      layer$options$pch <- 21
    }
    # If this is the first layer, set it as the main layer automatically
    # and adapt export dimensions to the dataset's aspect ratio
    if (length(state$layers) == 0) {
      lm$set_main_layer_id(layer$id)

      sf_obj <- data_list()[[info$name]]
      ratio <- tryCatch(
        mapsf::mf_get_ratio(x = sf_obj),
        error = function(e) NULL
      )
      if (!is.null(ratio) && length(ratio) == 2) {
        if (ratio[1] >= ratio[2]) {
          # Dataset is wider: fix width, derive height
          state$export$width <- get_optimal_map_size(
            browser_width = input$browser_width
          )
          state$export$height <- NULL
          state$export$strategy <- "define_width"
        } else {
          # Dataset is taller: fix height, derive width
          state$export$height <- get_optimal_map_size(
            browser_height = input$browser_height
          )
          state$export$width <- NULL
          state$export$strategy <- "define_height"
        }
      } else {
        # Fallback to default dimensions if ratio can't be computed
        state$export$width <- get_optimal_map_size(
          browser_width = input$browser_width
        )
        state$export$height <- get_optimal_map_size(
          browser_height = input$browser_height
        )
        state$export$strategy <- "define_both"
      }
    }
    state$layers <- c(state$layers, list(layer))
  })

  # When user clicks "remove layer" in the data manager
  shiny::observeEvent(dm$remove_from_data(), {
    info <- dm$remove_from_data()
    shiny::req(info)
    # Remove from data_list
    new_list <- data_list()
    new_list[[info$name]] <- NULL
    data_list(new_list)
    # Remove from mapsf_env
    rm(list = info$name, envir = mapsf_env)
    # Remove from state$data_env for code generation
    state$data_env <- setdiff(state$data_env, info$name)
    # Remove any layers using this dataset from state$layers
    # TODO: maybe we should display a warning or a confirmation modal...
    state$layers <- Filter(
      function(layer) layer$data_name != info$name,
      state$layers
    )
  })

  # When user clicks "view attributes table" in the data manager
  shiny::observeEvent(dm$view_table(), {
    info <- dm$view_table()
    shiny::req(info)
    # Get the dataset and remove the geometry column for display
    dataset <- sf::st_drop_geometry(data_list()[[info$name]])
    # Show the modal with the DT table and a "Close" button
    shiny::showModal(
      shiny::modalDialog(
        title = i18n$t("Attribute table"),
        # Is there any variables in the dataset?
        if (ncol(dataset) == 0) {
          shiny::tags$p(
            i18n$t("No attributes to display (the dataset only has geometry)."),
            class = "text-center"
          )
        } else {
          DT::renderDataTable(
            dataset,
            options = list(
              pageLength = 10,
              scrollX = TRUE,
              scrollY = "65vh"
            ),
            selection = 'none'
          )
        },
        footer = shiny::modalButton(i18n$t("Close")),
        size = "xl",
        easyClose = TRUE
      )
    )
  })

  # Layer manager module
  lm <- layer_manager_server("layers", state = state, i18n = i18n)

  # Keep export$x in sync with the main layer selected in the layer manager
  # If no layer is explicitly set as main (main_layer_id is NULL), fall back
  # to the first (bottom-most) layer so the map always has a valid ref
  shiny::observe({
    mid <- lm$main_layer_id()
    lyrs <- state$layers
    if (!is.null(mid)) {
      ids <- vapply(lyrs, `[[`, character(1), "id")
      idx <- which(ids == mid)
      # Guard against race condition where mid is not yet present in lyrs
      if (length(idx) == 1L) {
        state$export$x <- as.symbol(lyrs[[idx]]$data_name)
      }
    } else if (length(lyrs) > 0) {
      state$export$x <- as.symbol(lyrs[[1]]$data_name)
    } else {
      state$export$x <- NULL
    }
  })

  # Editing layer tracking
  editing_layer_id <- shiny::reactiveVal(NULL)

  # Reactive for the currently edited layer based on editing_layer_id
  editing_layer <- shiny::reactive({
    lid <- editing_layer_id()
    if (is.null(lid)) {
      return(NULL)
    }
    lyrs <- state$layers
    idx <- which(vapply(lyrs, function(l) l$id, character(1)) == lid)
    if (length(idx) == 0) {
      return(NULL)
    }
    return(lyrs[[idx]])
  })

  # Portrayal panel visibility
  portrayal_panel_visible <- shiny::reactiveVal(FALSE)
  portrayal_open_counter <- shiny::reactiveVal(0)

  output$portrayal_panel <- shiny::renderUI({
    if (!portrayal_panel_visible()) {
      return(NULL)
    }
    layer <- shiny::isolate(editing_layer())
    if (is.null(layer)) {
      return(NULL)
    }
    panel_portrayal_ui(shiny::NS("portrayal_panel"), i18n, layer$data_name)
  })

  shiny::observeEvent(
    portrayal_panel_visible(),
    {
      if (!portrayal_panel_visible()) {
        return()
      }
      panel_portrayal_server(
        id = "portrayal_panel",
        state = state,
        editing_layer_r = editing_layer,
        data_list_rv = data_list,
        close_panel = portrayal_panel_visible,
        prefill_trigger = shiny::reactive(portrayal_open_counter()),
        i18n = i18n,
        map_click = map_click
      )
    },
    ignoreInit = TRUE,
    once = TRUE
  )

  # When user clicks "configure" on a layer,
  # open the portrayal panel and set (or change) the editing layer
  shiny::observeEvent(lm$configure(), {
    info <- lm$configure()
    shiny::req(info)
    # Close parameter panel if open
    if (isTRUE(panel_visible())) {
      panel_visible(FALSE)
      panel_mode(NULL)
    }
    # Set the editing layer ID to open the portrayal panel for that layer
    editing_layer_id(info$layer_id)
    portrayal_panel_visible(TRUE)
    portrayal_open_counter(portrayal_open_counter() + 1)
  })

  # Copy code to clipboard
  shiny::observeEvent(input$copy_code, {
    script_text <- build_script(state)
    # Escape backslashes and backticks to avoid breaking the JS literal template stuff
    script_escaped <- gsub("`", "\\\\`", gsub("\\\\", "\\\\\\\\", script_text))
    shinyjs::runjs(sprintf(
      "navigator.clipboard.writeText(`%s`)",
      script_escaped
    ))
  })

  # Render code output
  # suspendWhenHidden = FALSE ensures Shiny renders the output even when the
  # code panel is hidden (display:none), so content is ready on first open.
  output$code <- shiny::renderUI({
    shiny::req(length(state$layers) > 0)
    code_str <- build_script(state)
    # TODO: find a way to improve code formatting
    return(
      shiny::tags$pre(
        class = "rounded px-1 py-0 m-0",
        shiny::tags$code(
          class = "language-r",
          c(code_str)
        )
      )
    )
  })
  shiny::outputOptions(output, "code", suspendWhenHidden = FALSE)

  # Render map
  output$map <- shiny::renderImage(
    {
      lyrs <- state$layers
      export <- state$export
      shiny::req(length(lyrs) > 0, !is.null(export), !is.null(export$x))

      # Reset theme to base before running current state
      # (because this is a global setting in mapsf and all
      # shiny sessions share the same R process)
      mapsf::mf_theme("base")

      # Temporary file for the PNG
      f <- tempfile(fileext = ".png")

      # Export step, always to PNG for rendering in shiny
      exp <- clean_exp_step(export, convert_units = FALSE)
      exp$filename <- f
      do.call(mapsf::mf_png, exp, envir = mapsf_env)

      # Intercept messages during rendering to display them as toasts instead
      # of in the R console
      withCallingHandlers(
        {
          # Run the current state to draw the map
          run_state(state, env = mapsf_env)
        },
        message = function(m) {
          bslib::show_toast(
            toast = bslib::toast(
              m$message,
              duration_s = 5,
              id = "notification-render-message",
              type = "warning",
              position = "top-center"
            )
          )
          invokeRestart("muffleMessage")
        }
      )

      # Compute the extent of the plotting region in map units
      mar <- getOption("mapsf.mar")

      # Get the current graphics parameters and restore them on exit
      oldpar <- graphics::par(no.readonly = TRUE)
      on.exit(graphics::par(oldpar), add = TRUE)

      # Set margin and get coords of plot zone
      graphics::par(mar = mar)
      usr <- graphics::par('usr')

      x <- (graphics::par("mai") / graphics::par("mar"))[1]

      # Handle case where x is NaN
      # (can happen when par("mar") has a zero value in
      # first position, which can happen with some themes)
      if (is.nan(x) || is.infinite(x)) {
        x <- 0.2
      }

      # The actual extent
      current_map_extent <- c(
        usr[1] - mar[2] * x * graphics::xinch(1),
        usr[2] + mar[4] * x * graphics::xinch(1),
        usr[3] - mar[1] * x * graphics::yinch(1),
        usr[4] + mar[3] * x * graphics::yinch(1)
      )

      # Store it as an attr of the state to avoid reactivity issues
      # (since we shouldn't write to state in a render function, but the cheapest way
      # to compute the map extent is to do it when the image is actually rendered)
      attr(state, "settings")$current_map_extent <- current_map_extent

      # Read image size
      dims <- grDevices::dev.size("px")

      # Also store the computed dimensions as an attr of the state
      attr(state, "settings")$computed_dimensions <- list(
        width = dims[1],
        height = dims[2]
      )

      # Finish export
      grDevices::dev.off()

      # Return the filename to delete after rendering
      return(list(src = f, alt = "Map image"))
    },
    deleteFile = TRUE
  )

  # We need a reactive value to pass the map_click input to the panels that need it
  map_click <- shiny::reactive({
    input$map_click
  })

  # Style for map elements submenu
  shiny::observeEvent(input$show_map_elements, {
    if (input$show_map_elements %% 2 == 1) {
      shinyjs::addClass("show_map_elements", "button-expanded-submenu")
      shinyjs::removeClass("show_map_elements", "mb-2")
    } else {
      shinyjs::removeClass("show_map_elements", "button-expanded-submenu")
      shinyjs::addClass("show_map_elements", "mb-2")
    }
  })

  # Parameter panel management
  panel_visible <- shiny::reactiveVal(FALSE)
  panel_mode <- shiny::reactiveVal(NULL)

  # Event to open specific panels
  panel_title_open_counter <- shiny::reactiveVal(0)
  panel_credits_open_counter <- shiny::reactiveVal(0)
  panel_theme_open_counter <- shiny::reactiveVal(0)
  panel_dimensions_open_counter <- shiny::reactiveVal(0)
  panel_export_open_counter <- shiny::reactiveVal(0)
  panel_scale_open_counter <- shiny::reactiveVal(0)
  panel_arrow_open_counter <- shiny::reactiveVal(0)
  panel_logo_open_counter <- shiny::reactiveVal(0)
  panel_text_open_counter <- shiny::reactiveVal(0)
  panel_frame_open_counter <- shiny::reactiveVal(0)

  # Helper to open parameter panel in a given specific mode
  # and close portrayal panel if open
  open_parameter_panel <- function(mode) {
    if (isTRUE(portrayal_panel_visible())) {
      portrayal_panel_visible(FALSE)
      editing_layer_id(NULL)
    }

    panel_mode(mode)
    panel_visible(TRUE)

    counter_fn <- switch(
      mode,
      title = panel_title_open_counter,
      credits = panel_credits_open_counter,
      theme = panel_theme_open_counter,
      dimensions = panel_dimensions_open_counter,
      export = panel_export_open_counter,
      scale = panel_scale_open_counter,
      arrow = panel_arrow_open_counter,
      logo = panel_logo_open_counter,
      text = panel_text_open_counter,
      frame = panel_frame_open_counter
    )
    counter_fn(counter_fn() + 1)
  }

  # Observe events on the various buttons
  # to open parameter panels
  shiny::observeEvent(input$open_title, {
    open_parameter_panel("title")
  })
  shiny::observeEvent(input$open_credits, {
    open_parameter_panel("credits")
  })
  shiny::observeEvent(input$open_theme, {
    open_parameter_panel("theme")
  })
  shiny::observeEvent(input$open_dimensions, {
    open_parameter_panel("dimensions")
  })
  shiny::observeEvent(input$open_export, {
    open_parameter_panel("export")
  })
  shiny::observeEvent(input$open_scale, {
    open_parameter_panel("scale")
  })
  shiny::observeEvent(input$open_arrow, {
    open_parameter_panel("arrow")
  })
  shiny::observeEvent(input$open_logo, {
    open_parameter_panel("logo")
  })
  shiny::observeEvent(input$open_text, {
    open_parameter_panel("text")
  })
  shiny::observeEvent(input$open_frame, {
    open_parameter_panel("frame")
  })

  # Registry of available panels
  registry <- list(
    title = list(
      title = "Title",
      ui = panel_title_ui,
      info_trigger = callout_info_trigger("title-info", i18n),
      server = function(id, parent_ns) {
        return(
          panel_title_server(
            id,
            parent_ns,
            state = state,
            prefill_trigger = shiny::reactive(panel_title_open_counter())
          )
        )
      }
    ),
    credits = list(
      title = "Credits",
      ui = panel_credits_ui,
      info_trigger = callout_info_trigger("credits-info", i18n),
      server = function(id, parent_ns) {
        return(
          panel_credits_server(
            id,
            parent_ns,
            state = state,
            prefill_trigger = shiny::reactive(panel_credits_open_counter())
          )
        )
      }
    ),
    theme = list(
      title = "Theme",
      ui = panel_theme_ui,
      info_trigger = callout_info_trigger("theme-info", i18n),
      server = function(id, parent_ns) {
        return(
          panel_theme_server(
            id,
            parent_ns,
            state = state,
            prefill_trigger = shiny::reactive(panel_theme_open_counter()),
            i18n = i18n
          )
        )
      }
    ),
    dimensions = list(
      title = "Dimensions",
      ui = panel_dimensions_ui,
      info_trigger = callout_info_trigger("dimensions-info", i18n),
      server = function(id, parent_ns) {
        return(
          panel_dimensions_server(
            id,
            parent_ns,
            state = state,
            prefill_trigger = shiny::reactive(panel_dimensions_open_counter()),
            i18n = i18n
          )
        )
      }
    ),
    export = list(
      title = "Export settings",
      ui = panel_export_ui,
      info_trigger = callout_info_trigger("export-info", i18n),
      server = function(id, parent_ns) {
        return(
          panel_export_server(
            id,
            parent_ns,
            state = state,
            prefill_trigger = shiny::reactive(panel_export_open_counter())
          )
        )
      }
    ),
    arrow = list(
      title = "North arrow",
      ui = panel_arrow_ui,
      info_trigger = callout_info_trigger("arrow-info", i18n),
      server = function(id, parent_ns) {
        return(
          panel_arrow_server(
            id,
            parent_ns,
            state = state,
            prefill_trigger = shiny::reactive(panel_arrow_open_counter()),
            map_click = map_click,
            i18n = i18n
          )
        )
      }
    ),
    scale = list(
      title = "Scale bar",
      ui = panel_scale_ui,
      info_trigger = callout_info_trigger("scale-info", i18n),
      server = function(id, parent_ns) {
        return(
          panel_scale_server(
            id,
            parent_ns,
            state = state,
            prefill_trigger = shiny::reactive(panel_scale_open_counter()),
            data_list_rv = data_list,
            map_click = map_click,
            i18n = i18n
          )
        )
      }
    ),
    logo = list(
      title = "Logo",
      ui = panel_logo_ui,
      info_trigger = callout_info_trigger("logo-info", i18n),
      server = function(id, parent_ns) {
        return(
          panel_logo_server(
            id,
            parent_ns,
            state = state,
            prefill_trigger = shiny::reactive(panel_logo_open_counter()),
            map_click = map_click,
            i18n = i18n
          )
        )
      }
    ),
    text = list(
      title = "Text element",
      ui = panel_text_ui,
      info_trigger = callout_info_trigger("text-info", i18n),
      server = function(id, parent_ns) {
        return(
          panel_text_server(
            id,
            parent_ns,
            state = state,
            prefill_trigger = shiny::reactive(panel_text_open_counter()),
            map_click = map_click,
            i18n = i18n
          )
        )
      }
    ),
    frame = list(
      title = "Frame",
      ui = panel_frame_ui,
      info_trigger = callout_info_trigger("frame-info", i18n),
      server = function(id, parent_ns) {
        return(
          panel_frame_server(
            id,
            parent_ns,
            state = state,
            prefill_trigger = shiny::reactive(panel_frame_open_counter()),
            map_click = map_click,
            i18n = i18n
          )
        )
      }
    )
  )

  # The acctual panel module
  panel_out <- param_panel_server(
    id = "param",
    visible_r = shiny::reactive(panel_visible()),
    mode_r = shiny::reactive(panel_mode()),
    registry = registry,
    i18n = i18n
  )

  # Handle panel close from the "Fermer" button
  shiny::observeEvent(
    panel_out$close(),
    {
      panel_visible(FALSE)
    },
    ignoreInit = TRUE
  )

  # About modal
  shinyjs::onclick("about_info", {
    run_about_modal(output, i18n)
  })
}

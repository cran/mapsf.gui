#' Build one clickable row for the file layer table.
#' Mirrors env_dataset_row() but uses fileRowToggle and filePreviewRequest.
#' @param meta A single element from read_file_layers_meta()
#' @param crs_status One of "reference", "ok", "mismatch", "unknown"
#' @param i18n Translator
#' @noRd
file_layer_row <- function(meta, crs_status, i18n) {
  row_id <- paste0("file_row_", make.names(meta$name))
  preview_id <- paste0("file_preview_btn_", make.names(meta$name))

  mismatch_class <- if (crs_status == "mismatch") {
    " env-row-crs-mismatch"
  } else {
    ""
  }

  unsupported_class <- if (!meta$supported) {
    " env-row-disabled"
  } else {
    ""
  }

  shiny::tags$div(
    id = row_id,
    class = paste0("env-dataset-row", mismatch_class, unsupported_class),
    `data-layername` = meta$name,
    `data-crs` = meta$crs_name,
    onclick = sprintf("fileRowToggle('%s')", meta$name),

    # Left: check indicator
    shiny::tags$div(
      class = "env-row-check",
      shiny::tags$span(
        class = "env-row-check-icon",
        phosphoricons::ph("square", weight = "regular")
      )
    ),

    # Center: name + badges
    shiny::tags$div(
      class = "env-row-body",
      shiny::tags$div(class = "env-row-name", meta$name),
      shiny::tags$div(
        class = "env-row-badges",
        shiny::tags$span(
          class = "text-muted me-2",
          style = "font-size:0.78rem;",
          phosphoricons::ph(
            "rows",
            weight = "regular",
            title = i18n$t("Features")
          ),
          " ",
          meta$n_features,
          " ",
          i18n$t("features")
        ),
        if (!is.na(meta$n_vars)) {
          shiny::tags$span(
            class = "text-muted me-2",
            style = "font-size:0.78rem;",
            phosphoricons::ph(
              "columns",
              weight = "regular",
              title = i18n$t("Variables")
            ),
            " ",
            meta$n_vars,
            " ",
            i18n$t("variables")
          )
        },
        geom_badge(meta$geom_type),
        " ",
        crs_badge(meta$crs_name, crs_status)
      )
    ),

    # Right: preview button (stopPropagation so it doesn't toggle selection)
    shiny::tags$div(
      class = "env-row-actions",
      shiny::tags$button(
        id = preview_id,
        class = "btn btn-sm btn-outline-secondary env-preview-btn",
        type = "button",
        title = i18n$t("Preview"),
        onclick = sprintf(
          "event.stopPropagation(); filePreviewRequest('%s');",
          meta$name
        ),
        phosphoricons::ph("eye", weight = "regular")
      )
    )
  )
}

#' Build the file import tab content.
#' Contains the fileInput, the dynamic layer table, CRS alert and preview panel.
#' @param i18n Translator
#' @noRd
file_tab_ui <- function(i18n) {
  shiny::tagList(
    shiny::fileInput(
      "upload_file",
      "Shapefile / GeoJSON / GeoPackage / KML / GML",
      multiple = TRUE,
      accept = c(
        ".shp",
        ".shx",
        ".dbf",
        ".prj",
        ".cpg",
        ".geojson",
        ".json",
        ".gpkg",
        ".kml",
        ".gml"
      )
    ),

    # Dynamic layer table (rendered by server after file upload)
    shiny::uiOutput("file_layer_table"),

    # CRS alert zone (populated by server)
    shiny::uiOutput("file_crs_alert"),

    # Preview panel (hidden by default, same structure as env panel)
    shiny::tags$div(
      id = "file-preview-panel",
      class = "env-preview-panel",
      style = "display:none;",
      shiny::tags$div(
        class = "env-preview-header",
        shiny::tags$span(
          id = "file-preview-title",
          class = "fw-semibold",
          ""
        ),
        shiny::tags$button(
          class = "btn btn-sm btn-outline-secondary",
          type = "button",
          onclick = "fileClosePreview();",
          phosphoricons::ph("x", weight = "regular"),
          " ",
          i18n$t("Close preview")
        )
      ),
      shiny::tags$div(
        class = "env-preview-body",
        shiny::tags$div(
          class = "env-preview-plot-wrap",
          shiny::plotOutput("file_preview_plot", height = "180px")
        ),
        shiny::tags$div(
          class = "env-preview-table-wrap",
          DT::dataTableOutput("file_preview_table")
        )
      )
    )
  )
}

#' Build the badge for one CRS, colored based on compatibility
#' @param crs_name CRS label string
#' @param status One of "reference", "ok", "mismatch", "unknown"
#' @noRd
crs_badge <- function(crs_name, status) {
  cls <- switch(
    status,
    reference = "badge text-bg-primary",
    ok = "badge text-bg-success",
    mismatch = "badge text-bg-danger",
    "badge text-bg-secondary"
  )
  label <- if (!is.null(status) && status == "reference") {
    paste0(crs_name, " \u2605")
  } else {
    crs_name
  }
  return(shiny::tags$span(class = cls, style = "font-size:0.7rem;", label))
}

#' Build the geometry type badge
#' @noRd
geom_badge <- function(geom_type) {
  return(shiny::tags$span(
    class = "badge text-bg-secondary",
    style = "font-size:0.7rem;",
    geom_type
  ))
}

#' Build one clickable row for the env dataset table
#' @param meta A single element from list_sf_datasets_meta()
#' @param crs_status One of "reference", "ok", "mismatch", "unknown"
#' @param i18n Translator
#' @noRd
env_dataset_row <- function(meta, crs_status, i18n) {
  row_id <- paste0("env_row_", meta$name)
  preview_id <- paste0("env_preview_btn_", meta$name)

  mismatch_class <- if (crs_status == "mismatch") {
    " env-row-crs-mismatch"
  } else {
    ""
  }

  unsupported_class <- if (!meta$supported) {
    " env-row-disabled"
  } else {
    ""
  }

  shiny::tags$div(
    id = row_id,
    class = paste0("env-dataset-row", mismatch_class, unsupported_class),
    `data-dsname` = meta$name,
    `data-crs` = meta$crs_name,
    onclick = sprintf("envRowToggle('%s')", meta$name),

    # Left: check indicator
    shiny::tags$div(
      class = "env-row-check",
      shiny::tags$span(
        class = "env-row-check-icon",
        phosphoricons::ph("square", weight = "regular")
      )
    ),

    # Center: name + badges
    shiny::tags$div(
      class = "env-row-body",
      shiny::tags$div(
        class = "env-row-name",
        meta$name
      ),
      shiny::tags$div(
        class = "env-row-badges",
        shiny::tags$span(
          class = "text-muted me-2",
          style = "font-size:0.78rem;",
          phosphoricons::ph(
            "rows",
            weight = "regular",
            title = i18n$t("Features")
          ),
          " ",
          meta$n_features,
          " ",
          i18n$t("features")
        ),
        shiny::tags$span(
          class = "text-muted me-2",
          style = "font-size:0.78rem;",
          phosphoricons::ph(
            "columns",
            weight = "regular",
            title = i18n$t("Variables")
          ),
          " ",
          meta$n_vars,
          " ",
          i18n$t("variables")
        ),
        geom_badge(meta$geom_type),
        " ",
        crs_badge(meta$crs_name, crs_status)
      )
    ),

    # Right: preview button (we use stopPropagation so it doesn't toggle selection)
    shiny::tags$div(
      class = "env-row-actions",
      shiny::tags$button(
        id = preview_id,
        class = "btn btn-sm btn-outline-secondary env-preview-btn",
        type = "button",
        title = i18n$t("Preview"),
        onclick = sprintf(
          "event.stopPropagation(); envPreviewRequest('%s');",
          meta$name
        ),
        phosphoricons::ph("eye", weight = "regular")
      )
    )
  )
}

#' Build the full env import tab content
#' @param env_meta Named list from list_sf_datasets_meta()
#' @param ref_crs CRS input string of already-imported data, or NULL
#' @param i18n Translator
#' @noRd
env_tab_ui <- function(env_meta, ref_crs, i18n) {
  if (length(env_meta) == 0) {
    return(shiny::tags$div(
      class = "text-muted text-center py-4",
      phosphoricons::ph("database", weight = "regular"),
      " ",
      i18n$t("No sf dataset found in the environment")
    ))
  }

  # Determine CRS status of each dataset
  rows <- lapply(env_meta, function(meta) {
    status <- if (is.null(ref_crs)) {
      "unknown"
    } else if (identical(meta$crs_name, ref_crs)) {
      "ok"
    } else {
      "mismatch"
    }
    env_dataset_row(meta, status, i18n)
  })

  # Header with column labels
  header <- shiny::tags$div(
    class = "env-table-header",
    shiny::tags$div(class = "env-th-check", ""),
    shiny::tags$div(class = "env-th-body", i18n$t("Datasets")),
    shiny::tags$div(class = "env-th-actions", "")
  )

  shiny::tagList(
    # Ref CRS info if relevant
    if (!is.null(ref_crs)) {
      shiny::tags$div(
        class = "alert alert-info py-1 px-2 mb-2",
        style = "font-size:0.82rem;",
        phosphoricons::ph("info", weight = "fill"),
        " ",
        i18n$t("Reference CRS (from already imported data):"),
        " ",
        shiny::tags$strong(ref_crs)
      )
    },

    # The dataset table
    shiny::tags$div(
      class = "env-dataset-table",
      header,
      shiny::tags$div(id = "env-dataset-rows", rows)
    ),

    # CRS alert zone (populated by server)
    shiny::uiOutput("env_crs_alert"),

    # Preview panel (hidden by default)
    shiny::tags$div(
      id = "env-preview-panel",
      class = "env-preview-panel",
      style = "display:none;",
      shiny::tags$div(
        class = "env-preview-header",
        shiny::tags$span(
          id = "env-preview-title",
          class = "fw-semibold",
          ""
        ),
        shiny::tags$button(
          class = "btn btn-sm btn-outline-secondary",
          type = "button",
          onclick = "envClosePreview();",
          phosphoricons::ph("x", weight = "regular"),
          " ",
          i18n$t("Close preview")
        )
      ),
      shiny::tags$div(
        class = "env-preview-body",
        shiny::tags$div(
          class = "env-preview-plot-wrap",
          shiny::plotOutput("env_preview_plot", height = "180px")
        ),
        shiny::tags$div(
          class = "env-preview-table-wrap",
          DT::dataTableOutput("env_preview_table")
        )
      )
    ),
  )
}

#' Main import modal UI
#' @param env_meta Named list from list_sf_datasets_meta()
#' @param ref_crs CRS of already-imported data, or NULL
#' @param i18n Translator
#' @noRd
import_modal_ui <- function(env_meta = list(), ref_crs = NULL, i18n) {
  t1 <- i18n$t("My R environment")
  t2 <- i18n$t("File")
  choices_import_source <- stats::setNames(
    list("env", "file"),
    c(t1, t2)
  )

  return(
    shiny::showModal(
      shiny::modalDialog(
        title = i18n$t("Import data"),
        # Using a tabset is probably better, but some issues where encountered with conditionalPanel
        # + tabPanel (cf. code below). So using radioButtons (+ a lot of CSS to make them
        # look like a tab panel) for now.
        shiny::radioButtons(
          "import_source",
          i18n$t("Source"),
          choices = choices_import_source,
          selected = "env",
          inline = TRUE
        ),
        shiny::conditionalPanel(
          condition = sprintf("input['%s'] == 'env'", "import_source"),
          env_tab_ui(env_meta, ref_crs, i18n)
        ),
        shiny::conditionalPanel(
          condition = sprintf("input['%s'] == 'file'", "import_source"),
          file_tab_ui(i18n)
        ),
        footer = shiny::tagList(
          shiny::modalButton(i18n$t("Cancel")),
          shiny::tagAppendAttributes(
            shiny::actionButton("confirm_import", i18n$t("Import")),
            disabled = ""
          )
        ),
        size = "l",
        easyClose = TRUE
      )
    )
  )
}

#' Server-side logic for the import modal.
#' Handles CRS alert, dataset preview, and import confirmation.
#' @param input,output,session Standard shiny server parameters
#' @param data_list A reactiveVal holding the current list of imported sf objects
#' @param mapsf_env The environment where imported datasets are assigned
#' @param state The app state object
#' @param i18n Translator
#' @noRd
import_modal_server <- function(
  input,
  output,
  session,
  data_list,
  mapsf_env,
  state,
  i18n
) {
  # Reactive holding resolved file path and base name after upload
  file_path_resolved <- shiny::reactiveVal(NULL)
  file_base_resolved <- shiny::reactiveVal(NULL)
  # Reactive holding layer metadata list from the uploaded file
  file_layers_meta <- shiny::reactiveVal(list())
  # Reactive holding an error message for the layer table (NULL = no error)
  file_table_error <- shiny::reactiveVal(NULL)

  # Reactive holding the name of the dataset currently previewed in env tab
  preview_dataset <- shiny::reactiveVal(NULL)
  # Reactive holding the layer name currently previewed in file tab
  file_preview_layer <- shiny::reactiveVal(NULL)

  shiny::observeEvent(input$open_import_modal, {
    # Reset file import state so previous uploads don't bleed into new sessions
    file_path_resolved(NULL)
    file_base_resolved(NULL)
    file_layers_meta(list())
    file_table_error(NULL)
    file_preview_layer(NULL)
    env_meta <- list_sf_datasets_meta()
    dl <- data_list()
    ref_crs <- if (length(dl) > 0) sf::st_crs(dl[[1]])$input else NULL
    import_modal_ui(env_meta = env_meta, ref_crs = ref_crs, i18n = i18n)
  })

  output$env_crs_alert <- shiny::renderUI({
    selected <- input$env_selected_datasets
    if (is.null(selected) || length(selected) < 2) {
      return(NULL)
    }
    env_meta <- list_sf_datasets_meta()
    selected_crs <- unique(vapply(
      selected,
      function(nm) {
        if (!is.null(env_meta[[nm]])) env_meta[[nm]]$crs_name else "Unknown"
      },
      character(1)
    ))
    if (length(selected_crs) > 1) {
      shiny::tags$div(
        class = "alert alert-warning py-2 px-2 mt-2",
        style = "font-size:0.82rem;",
        phosphoricons::ph("warning", weight = "fill"),
        " ",
        i18n$t(
          "CRS conflict: selected datasets use different coordinate reference systems."
        ),
        " ",
        i18n$t("Consider reprojecting before use.")
      )
    }
  })

  shiny::observeEvent(
    input$env_preview_request,
    {
      nm <- input$env_preview_request
      preview_dataset(nm)
      if (!is.null(nm)) {
        session$sendCustomMessage("showEnvPreview", nm)
      }
    },
    ignoreNULL = FALSE
  )

  output$env_preview_plot <- shiny::renderPlot({
    nm <- preview_dataset()
    shiny::req(nm)
    obj <- tryCatch(get(nm, envir = .GlobalEnv), error = function(e) NULL)
    shiny::req(obj)
    oldpar <- graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(oldpar), add = TRUE)
    graphics::par(mar = c(0, 0, 0, 0))
    plot(sf::st_geometry(obj), col = "#aec6cf", border = "#336699", lwd = 0.6)
  })

  output$env_preview_table <- DT::renderDT(
    {
      nm <- preview_dataset()
      shiny::req(nm)
      obj <- tryCatch(get(nm, envir = .GlobalEnv), error = function(e) NULL)
      shiny::req(obj)
      utils::head(sf::st_drop_geometry(obj), 6)
    },
    options = list(dom = "t", scrollX = TRUE, pageLength = 6),
    selection = "none",
    rownames = FALSE
  )

  shiny::outputOptions(output, "env_preview_plot", suspendWhenHidden = FALSE)
  shiny::outputOptions(output, "env_preview_table", suspendWhenHidden = FALSE)

  shiny::observeEvent(input$upload_file, {
    files_df <- input$upload_file
    # Reset previous state
    file_layers_meta(list())
    file_table_error(NULL)
    file_path_resolved(NULL)

    fmt <- detect_upload_format(files_df$name)

    if (identical(fmt, "unknown")) {
      file_table_error(i18n$t("Unsupported file format."))
      return()
    }

    shp_idx <- which(tolower(tools::file_ext(files_df$name)) == "shp")
    shp_name <- if (length(shp_idx) > 0) {
      files_df$name[shp_idx[1]]
    } else {
      files_df$name[1]
    }
    file_base <- tools::file_path_sans_ext(shp_name)

    path <- tryCatch(
      if (identical(fmt, "shapefile")) {
        resolve_shapefile_path(files_df)
      } else {
        resolve_singlefile_path(files_df) # $datapath[1]
      },
      error = function(e) {
        file_table_error(conditionMessage(e))
        NULL
      }
    )
    if (is.null(path)) {
      return()
    }

    meta <- tryCatch(
      read_file_layers_meta(path, file_base),
      error = function(e) {
        file_table_error(
          paste(i18n$t("Could not read the file:"), conditionMessage(e))
        )
        NULL
      }
    )
    if (is.null(meta)) {
      return()
    }

    file_path_resolved(path)
    file_base_resolved(file_base)
    file_layers_meta(meta)
  })

  output$file_layer_table <- shiny::renderUI({
    err <- file_table_error()
    if (!is.null(err)) {
      return(shiny::tags$div(
        class = "alert alert-danger py-2 px-2",
        style = "font-size:0.82rem;",
        phosphoricons::ph("warning-circle", weight = "fill"),
        " ",
        err
      ))
    }

    meta <- file_layers_meta()
    if (length(meta) == 0) {
      return(NULL)
    }

    dl <- data_list()
    ref_crs <- if (length(dl) > 0) sf::st_crs(dl[[1]])$input else NULL

    rows <- lapply(meta, function(m) {
      status <- if (is.null(ref_crs)) {
        "unknown"
      } else if (identical(m$crs_name, ref_crs)) {
        "ok"
      } else {
        "mismatch"
      }
      file_layer_row(m, status, i18n)
    })

    header <- shiny::tags$div(
      class = "env-table-header",
      shiny::tags$div(class = "env-th-check", ""),
      shiny::tags$div(class = "env-th-body", i18n$t("Datasets")),
      shiny::tags$div(class = "env-th-actions", "")
    )

    shiny::tagList(
      if (!is.null(ref_crs)) {
        shiny::tags$div(
          class = "alert alert-info py-1 px-2 mb-2",
          style = "font-size:0.82rem;",
          phosphoricons::ph("info", weight = "fill"),
          " ",
          i18n$t("Reference CRS (from already imported data):"),
          " ",
          shiny::tags$strong(ref_crs)
        )
      },
      shiny::tags$div(
        class = "env-dataset-table",
        header,
        shiny::tags$div(id = "file-layer-rows", rows)
      )
    )
  })

  output$file_crs_alert <- shiny::renderUI({
    selected <- input$file_selected_layers
    if (is.null(selected) || length(selected) < 2) {
      return(NULL)
    }
    meta <- file_layers_meta()
    selected_crs <- unique(vapply(
      selected,
      function(nm) {
        if (!is.null(meta[[nm]])) meta[[nm]]$crs_name else "Unknown"
      },
      character(1)
    ))
    if (length(selected_crs) > 1) {
      shiny::tags$div(
        class = "alert alert-warning py-2 px-2 mt-2",
        style = "font-size:0.82rem;",
        phosphoricons::ph("warning", weight = "fill"),
        " ",
        i18n$t(
          "CRS conflict: selected layers use different coordinate reference systems."
        ),
        " ",
        i18n$t("Consider reprojecting before use.")
      )
    }
  })

  shiny::observeEvent(
    input$file_preview_request,
    {
      nm <- input$file_preview_request
      file_preview_layer(nm)
      if (!is.null(nm)) {
        session$sendCustomMessage("showFilePreview", nm)
      }
    },
    ignoreNULL = FALSE
  )

  output$file_preview_plot <- shiny::renderPlot({
    nm <- file_preview_layer()
    shiny::req(nm)
    path <- file_path_resolved()
    shiny::req(path)
    obj <- tryCatch(
      sf::st_read(path, layer = nm, quiet = TRUE),
      error = function(e) NULL
    )
    shiny::req(obj)
    oldpar <- graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(oldpar), add = TRUE)
    graphics::par(mar = c(0, 0, 0, 0))
    plot(sf::st_geometry(obj), col = "#aec6cf", border = "#336699", lwd = 0.6)
  })

  output$file_preview_table <- DT::renderDT(
    {
      nm <- file_preview_layer()
      shiny::req(nm)
      path <- file_path_resolved()
      shiny::req(path)
      obj <- tryCatch(
        sf::st_read(path, layer = nm, quiet = TRUE),
        error = function(e) NULL
      )
      shiny::req(obj)
      utils::head(sf::st_drop_geometry(obj), 6)
    },
    options = list(dom = "t", scrollX = TRUE, pageLength = 6),
    selection = "none",
    rownames = FALSE
  )

  shiny::outputOptions(output, "file_preview_plot", suspendWhenHidden = FALSE)
  shiny::outputOptions(output, "file_preview_table", suspendWhenHidden = FALSE)

  shiny::observeEvent(input$confirm_import, {
    src <- input$import_source %||% "env"

    if (identical(src, "file")) {
      # Import selected layer(s) from the uploaded file
      # (JS-tracked via input$file_selected_layers)
      selected <- input$file_selected_layers
      shiny::req(selected, length(selected) > 0)
      path <- file_path_resolved()
      shiny::req(path)
      meta <- file_layers_meta()
      for (nm in selected) {
        lyr <- tryCatch(
          sf::st_read(path, layer = nm, quiet = TRUE),
          error = function(e) NULL
        )
        if (is.null(lyr)) {
          next
        }
        # Use pre-computed collision-safe key
        key <- if (!is.null(meta[[nm]])) meta[[nm]]$key else make.names(nm)
        # Update variable choices
        new_list <- data_list()
        new_list[[key]] <- lyr
        data_list(new_list)
        # Track name for code generation
        state$data_ext[[key]] <- list(
          path = basename(path),
          layer = nm
        )
        # Add data to the mapsf_env
        assign(key, lyr, envir = mapsf_env)
      }
    } else if (identical(src, "env")) {
      # Handle import from environment (possibly multiple layers,
      # JS-tracked via input$env_selected_datasets)
      selected <- input$env_selected_datasets
      shiny::req(selected, length(selected) > 0)

      # Loop through selected names
      for (nm in selected) {
        lyr <- get(nm, envir = .GlobalEnv)
        # Update variable choices
        new_list <- data_list()
        new_list[[nm]] <- lyr
        data_list(new_list)

        # Add data to state data_env for code generation
        state$data_env <- unique(c(state$data_env, nm))

        # Add data to the mapsf_env
        assign(nm, lyr, envir = mapsf_env)
      }
    }
    shiny::removeModal()
  })
}

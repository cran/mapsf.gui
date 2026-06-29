description_export <- function(i18n) {
  return(shiny::markdown(i18n$t(
    "Two file formats are available for exporting maps: PNG and SVG.\n\nSVG export is the perfect solution for editing maps with desktop vector graphics software, such as Inkscape. SVG is a vector graphics file format.\n\nPNG export should be used for maps that do not require further modification. PNG is a raster graphics file format.\n\n**mf_png()** is the function used for PNG export, while **mf_svg()** is used for SVG export.\n\nBoth functions accept the same parameters for dimensions and resolution, which are crucial for ensuring the quality of the exported map.\n\n<a href='https://riatelab.github.io/mapsf/articles/how_to_export_maps.html' target='_blank'>&#x2197; Vignette about exporting maps</a>"
  )))
}

panel_export_ui <- function(ns, i18n) {
  shiny::tagList(
    shiny::tags$div(
      callout_info_block(
        "export-info",
        "mf_png / mf_svg",
        description_export(i18n)
      ),
      shiny::tags$h4('Fichier'),
      shiny::selectInput(
        ns('export_device'),
        bslib::tooltip(
          i18n$t('File format'),
          shiny::span(
            id = ns("export_device_tooltip"),
            shiny::tags$b("mf_png / mf_svg")
          )
        ),
        choices = c('png', 'svg'),
        selected = NULL,
        width = "100%",
        selectize = FALSE
      ),
      shiny::textInput(
        ns("export_filename"),
        bslib::tooltip(
          i18n$t("File name"),
          shiny::span(
            id = ns("export_filename_tooltip"),
            shiny::tags$b("filename")
          )
        ),
        width = "100%"
      ),
      shiny::downloadButton(
        ns("export"),
        i18n$t("Export"),
        class = "btn-primary w-100"
      )
    )
  )
}

panel_export_server <- function(
  id,
  parent_ns,
  state,
  prefill_trigger = shiny::reactive(0)
) {
  shiny::moduleServer(id, function(input, output, session) {
    update_filename_tooltip <- function(filename, device, delay = 0) {
      tv <- make_content_tooltip(
        paste(filename, device, sep = "."),
        quote = TRUE
      )
      update_tooltip(session$ns, "export", "filename", tv, delay)
    }

    update_device_tooltip <- function(device, delay = 0) {
      device_display <- ifelse(
        device == "png",
        "<b>mf_png(</b>...<b>)</b>",
        "<b>mf_svg(</b>...<b>)</b>"
      )
      tv <- make_content_tooltip(device_display)
      # We cant use our custom update_tooltip helper because we format
      # the tooltip content differently here
      selector <- paste("export", "device", "tooltip", sep = "_")
      shinyjs::runjs(sprintf(
        "setTimeout(() => { document.getElementById('%s').innerHTML = '%s'; }, %d)",
        session$ns(selector),
        tv,
        delay
      ))
    }

    # Prefill with current state when panel is opened
    shiny::observeEvent(
      prefill_trigger(),
      {
        shiny::updateTextInput(
          session,
          "export_filename",
          value = state$export$filename
        )
        shiny::updateSelectInput(
          session,
          "export_device",
          selected = state$export$device
        )

        update_filename_tooltip(
          state$export$filename,
          state$export$device,
          delay = 20
        )
        update_device_tooltip(state$export$device, delay = 20)
      },
      ignoreInit = FALSE
    )

    shiny::observeEvent(input$export_device, {
      state$export$device <- input$export_device
      update_device_tooltip(state$export$device)
      update_filename_tooltip(state$export$filename, state$export$device)
    })

    shiny::observeEvent(input$export_filename, {
      state$export$filename <- input$export_filename
      update_filename_tooltip(state$export$filename, state$export$device)
    })

    # Handle export logic
    # Export PNG or SVG
    output$export <- shiny::downloadHandler(
      filename = function() {
        return(paste0(state$export$filename, ".", state$export$device))
      },
      content = function(file) {
        shiny::req(length(state$layers) > 0)

        width <- if (!is.null(state$export$width)) {
          state$export$width
        } else {
          compute_dimension(state, "width")
        }
        height <- if (!is.null(state$export$height)) {
          state$export$height
        } else {
          compute_dimension(state, "height")
        }

        # Reset theme to base for export
        # (because this is a global setting in mapsf and all
        # shiny sessions share the same R process)
        mapsf::mf_theme("base")
        if (state$export$device == "png") {
          grDevices::png(
            file,
            width = width,
            height = height,
            res = state$export$res
          )
        } else {
          grDevices::svg(
            file,
            width = width / 96,
            height = height / 96
          )
        }
        on.exit(grDevices::dev.off())
        run_state(state, attr(state, "settings")$mapsf_env)
        return(invisible(TRUE))
      },
      contentType = NULL # Determine content type by file extension
    )
    return(list())
  })
}

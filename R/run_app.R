#' Run the mapsf.gui Shiny app
#' @param data Optional list of sf objects to load at launch
#' @param viewer Viewer type: "browser" (default), "pane", or "dialog"
#' @param stop_on_close If TRUE (default), the app will stop when the viewer is closed.
#' Set to FALSE to keep the app running. Note that reloading the app in your browser
#' (with F5 for example) counts as closing the viewer, so if you set this to TRUE,
#' the app will stop when you reload it. Setting this to FALSE allows you to reload the app
#' in your browser without stopping it, but you will need to stop the app manually
#' (by doing Ctrl + C in the console or clicking the stop button in RStudio)
#' when you are done.
#' @export
#' @returns This function opens a browser, a pane or a dialog and returns nothing.
#' @examples
#' if (interactive()) {
#'   # Run the app in the browser with no data
#'   run_app()
#'
#'   # Run the app in a dialog with no data
#'   run_app(viewer = "dialog")
#'
#'   # Run the app with example data from mapsf package
#'   mtq <- mapsf::mf_get_mtq()
#'   run_app(data = list(mtq = mtq))
#'
#'   # Run the app with multiple example data and without stopping on close
#'   # (so that you can reload it in the browser without stopping it)
#'   mtq <- mapsf::mf_get_mtq()
#'   pts <- mapsf::mf_get_mtq("points")
#'   run_app(data = list(mtq = mtq, pts = pts), stop_on_close = FALSE)
#' }
run_app <- function(
  data = NULL,
  viewer = "browser",
  stop_on_close = TRUE
) {
  viewer <- match.arg(viewer, choices = c("dialog", "pane", "browser"))

  if (viewer == "browser") {
    inviewer <- shiny::browserViewer()
  } else if (viewer == "pane") {
    inviewer <- shiny::paneViewer(minHeight = "maximize")
  } else {
    inviewer <- shiny::dialogViewer(
      "mapsf.gui",
      width = 1200,
      height = 800
    )
  }

  # Initialize i18n
  i18n <- shiny.i18n::Translator$new(
    translation_json_path = system.file(
      "i18n/translations.json",
      package = "mapsf.gui"
    )
  )

  # Get old options before changing them
  old_opts <- options()
  # Restore old options on exit
  on.exit(options(old_opts), add = TRUE)
  # Set options for the app:
  # - Deactivate scientific notation for the plots
  # - Increase shiny.maxRequestSize to 50Mo to enable the import
  #   of large file from shiny::fileInput component
  options(scipen = 999, shiny.maxRequestSize = 50 * 1024^2)

  shiny::runGadget(
    app = ui(i18n),
    server = function(input, output, session) {
      return(
        server(
          data = data,
          input = input,
          output = output,
          session = session,
          stop_on_close = stop_on_close,
          i18n = i18n
        )
      )
    },
    viewer = inviewer
  )
}

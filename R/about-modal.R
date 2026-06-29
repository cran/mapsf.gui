package_info <- function(pkgs = c("sf", "mapsf", "maplegend")) {
  lapply(pkgs, function(pkg) {
    desc <- utils::packageDescription(pkg)
    list(
      package = pkg,
      version = as.character(utils::packageVersion(pkg)),
      license = desc$License %||% NA_character_,
      # title   = desc$Title %||% NA_character_,
      url = desc$URL %||% NA_character_
    )
  })
}

app_info <- function() {
  list(
    name = "mapsf.gui",
    version = as.character(utils::packageVersion("mapsf.gui")),
    license = utils::packageDescription("mapsf.gui")$License,
    source = "https://codeberg.org/riatelab/mapsf.gui"
  )
}

about_modal_ui <- function(app, deps, i18n) {
  return(
    shiny::modalDialog(
      title = i18n$t("About"),
      size = "l",
      easyClose = TRUE,
      footer = shiny::modalButton(i18n$t("Close")),
      shiny::tagList(
        shiny::h5(i18n$t("Application")),
        shiny::div(
          shiny::strong(app$name),
          shiny::br(),
          paste0(i18n$t("Version"), ": ", app$version),
          shiny::br(),
          paste0(i18n$t("License"), ": ", app$license),
          shiny::br(),
          if (!is.null(app$source)) {
            shiny::a(i18n$t("Source"), href = app$source, target = "_blank")
          }
        ),
        shiny::hr(),
        shiny::h5(i18n$t("Main dependencies")),
        shiny::tableOutput("about_deps_table"),
        shiny::hr(),
        shiny::h5(i18n$t("Environment")),
        shiny::tableOutput("about_env_table")
      )
    )
  )
}

run_about_modal <- function(output, i18n) {
  app <- app_info()
  deps <- package_info()
  df <- data.frame(
    Package = vapply(deps, `[[`, character(1), "package"),
    Version = vapply(deps, `[[`, character(1), "version"),
    Licence = vapply(deps, `[[`, character(1), "license"),
    URL = vapply(deps, `[[`, character(1), "url"),
    check.names = FALSE
  )
  names(df) <- c(i18n$t("Package"), i18n$t("Version"), i18n$t("License"), "URL")
  output$about_deps_table <- shiny::renderTable(
    df,
    striped = TRUE,
    hover = TRUE,
    spacing = "s",
    width = "100%"
  )
  shiny::showModal(about_modal_ui(app, deps, i18n))
  output$about_env_table <- shiny::renderTable(
    {
      ext <- sf::sf_extSoftVersion()
      data.frame(
        Key = c(
          "OS",
          "R",
          "Shiny",
          "bslib",
          "Timezone",
          "GDAL",
          "GEOS",
          "PROJ"
        ),
        Val = c(
          paste(Sys.info()[c("sysname", "release")], collapse = " "),
          R.version.string,
          as.character(utils::packageVersion("shiny")),
          as.character(utils::packageVersion("bslib")),
          Sys.timezone(),
          ext["GDAL"],
          ext["GEOS"],
          ext["proj.4"]
        ),
        check.names = FALSE
      )
    },
    colnames = FALSE,
    striped = TRUE,
    hover = TRUE,
    spacing = "s",
    width = "100%"
  )
}

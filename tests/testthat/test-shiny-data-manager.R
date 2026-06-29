# Tests for data_manager_server module

test_that("data_panel shows 'No imported dataset.' when data_list is empty", {
  skip_if_not_installed("shinytest2")
  i18n <- mock_i18n()

  app <- shinytest2::AppDriver$new(
    function() {
      library(mapsf.gui)
      shiny::shinyApp(
        ui = shiny::fluidPage(data_manager_ui("dm", i18n)),
        server = function(input, output, session) {
          data_list_rv <- shiny::reactiveVal(list())
          data_manager_server("dm", data_list_rv, i18n)
        }
      )
    },
    name = "dm-empty"
  )
  on.exit(app$stop())

  html <- app$get_html("#dm-data_panel")
  expect_true(grepl("No imported dataset.", html))
})

test_that("data_panel renders dataset buttons when data_list has entries", {
  skip_if_not_installed("shinytest2")
  i18n <- mock_i18n()
  poly <- make_sf_polygon("poly_test")

  app <- shinytest2::AppDriver$new(
    function() {
      library(mapsf.gui)
      shiny::shinyApp(
        ui = shiny::fluidPage(data_manager_ui("dm", i18n)),
        server = function(input, output, session) {
          data_list_rv <- shiny::reactiveVal(list(poly_test = poly))
          data_manager_server("dm", data_list_rv, i18n)
        }
      )
    },
    name = "dm-with-data"
  )
  on.exit(app$stop())

  html <- app$get_html("#dm-data_panel")
  expect_true(grepl("poly_test", html))
  expect_true(grepl("dm-add_poly_test", html))
  expect_true(grepl("dm-view_poly_test", html))
  expect_true(grepl("dm-remove_poly_test", html))
})

test_that("clicking 'add' triggers add_to_layers reactive", {
  skip_if_not_installed("shinytest2")
  i18n <- mock_i18n()
  poly <- make_sf_polygon("poly_test")

  app <- shinytest2::AppDriver$new(
    function() {
      library(mapsf.gui)
      shiny::shinyApp(
        ui = shiny::fluidPage(
          data_manager_ui("dm", i18n),
          shiny::verbatimTextOutput("trigger_out")
        ),
        server = function(input, output, session) {
          data_list_rv <- shiny::reactiveVal(list(poly_test = poly))
          mod <- data_manager_server("dm", data_list_rv, i18n)
          output$trigger_out <- shiny::renderText({
            t <- mod$add_to_layers()
            if (is.null(t)) "NULL" else t$name
          })
        }
      )
    },
    name = "dm-add-trigger"
  )
  on.exit(app$stop())

  expect_equal(app$get_text("#trigger_out"), "NULL")
  app$click("dm-add_poly_test")
  app$wait_for_idle()
  expect_equal(app$get_text("#trigger_out"), "poly_test")
})

test_that("clicking 'remove' triggers remove_from_data reactive", {
  skip_if_not_installed("shinytest2")
  i18n <- mock_i18n()
  poly <- make_sf_polygon("poly_test")

  app <- shinytest2::AppDriver$new(
    function() {
      library(mapsf.gui)
      shiny::shinyApp(
        ui = shiny::fluidPage(
          data_manager_ui("dm", i18n),
          shiny::verbatimTextOutput("trigger_out")
        ),
        server = function(input, output, session) {
          data_list_rv <- shiny::reactiveVal(list(poly_test = poly))
          mod <- data_manager_server("dm", data_list_rv, i18n)
          output$trigger_out <- shiny::renderText({
            t <- mod$remove_from_data()
            if (is.null(t)) "NULL" else t$name
          })
        }
      )
    },
    name = "dm-remove-trigger"
  )
  on.exit(app$stop())

  expect_equal(app$get_text("#trigger_out"), "NULL")
  app$click("dm-remove_poly_test")
  app$wait_for_idle()
  expect_equal(app$get_text("#trigger_out"), "poly_test")
})

test_that("clicking 'view' triggers view_table reactive", {
  skip_if_not_installed("shinytest2")
  i18n <- mock_i18n()
  poly <- make_sf_polygon("poly_test")

  app <- shinytest2::AppDriver$new(
    function() {
      library(mapsf.gui)
      shiny::shinyApp(
        ui = shiny::fluidPage(
          data_manager_ui("dm", i18n),
          shiny::verbatimTextOutput("trigger_out")
        ),
        server = function(input, output, session) {
          data_list_rv <- shiny::reactiveVal(list(poly_test = poly))
          mod <- data_manager_server("dm", data_list_rv, i18n)
          output$trigger_out <- shiny::renderText({
            t <- mod$view_table()
            if (is.null(t)) "NULL" else t$name
          })
        }
      )
    },
    name = "dm-view-trigger"
  )
  on.exit(app$stop())

  expect_equal(app$get_text("#trigger_out"), "NULL")
  app$click("dm-view_poly_test")
  app$wait_for_idle()
  expect_equal(app$get_text("#trigger_out"), "poly_test")
})

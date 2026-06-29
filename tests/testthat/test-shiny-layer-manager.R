# Tests for layer_manager_server module

test_that("layer_panel shows 'No layers added yet.' when layers is empty", {
  skip_if_not_installed("shinytest2")
  i18n <- mock_i18n()

  app <- shinytest2::AppDriver$new(
    function() {
      library(mapsf.gui)
      shiny::shinyApp(
        ui = shiny::fluidPage(layer_manager_ui("lm", i18n)),
        server = function(input, output, session) {
          state <- shiny::reactiveValues(layers = list())
          layer_manager_server("lm", state, i18n)
        }
      )
    },
    name = "lm-empty"
  )
  on.exit(app$stop())

  html <- app$get_html("#lm-layer_panel")
  expect_true(grepl("No layers added yet.", html))
})

test_that("layer_panel renders layer items when layers are present", {
  skip_if_not_installed("shinytest2")
  i18n <- mock_i18n()

  app <- shinytest2::AppDriver$new(
    function() {
      library(mapsf.gui)

      shiny::shinyApp(
        ui = shiny::fluidPage(layer_manager_ui("lm", i18n)),
        server = function(input, output, session) {
          state <- shiny::reactiveValues(
            layers = list(
              make_layer("layer_001", "poly_test")
            )
          )
          layer_manager_server("lm", state, i18n)
        }
      )
    },
    name = "lm-with-layer"
  )
  on.exit(app$stop())

  html <- app$get_html("#lm-layer_panel")
  # Test that the layer item is rendered and that we have only one layer item
  expect_equal(length(gregexpr("layer-item", html)[[1]]), 1)
})

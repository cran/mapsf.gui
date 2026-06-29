test_that("customNumericInput has the correct structure", {
  ui <- customNumericInput("my_id", "Mon label", 0)

  html <- as.character(ui)

  expect_true(grepl('id="my_id"', html))
  expect_true(grepl('id="my_id_required_feedback"', html))
  expect_true(grepl("display: none", html))
  expect_true(grepl("This field is required", html))
})

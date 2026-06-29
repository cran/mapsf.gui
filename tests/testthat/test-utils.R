test_that("is_supported_geom_type() accepts supported types", {
  expect_true(is_supported_geom_type("POINT"))
  expect_true(is_supported_geom_type("MULTIPOINT"))
  expect_true(is_supported_geom_type("POLYGON"))
  expect_true(is_supported_geom_type("MULTIPOLYGON"))
  expect_true(is_supported_geom_type("POINT/MULTIPOINT"))
  expect_true(is_supported_geom_type("POLYGON/MULTIPOLYGON"))
})

test_that("is_supported_geom_type() rejects unsupported types", {
  expect_false(is_supported_geom_type("LINESTRING"))
  expect_false(is_supported_geom_type("MULTILINESTRING"))
  expect_false(is_supported_geom_type("GEOMETRYCOLLECTION"))
  expect_false(is_supported_geom_type("UNKNOWN"))
  # Mixed types with supported and unsupported types should also return FALSE
  expect_false(is_supported_geom_type("POLYGON/LINESTRING"))
})

test_that("detect_file_format() returns the correct format", {
  expect_equal(detect_file_format("data.geojson"), "single")
  expect_equal(detect_file_format("data.json"), "single")
  expect_equal(detect_file_format("data.kml"), "single")
  expect_equal(detect_file_format("data.gml"), "single")
  expect_equal(detect_file_format("data.gpkg"), "multi")
  expect_equal(detect_file_format("data.shp"), "shapefile")
  expect_equal(detect_file_format("data.csv"), "unknown")
  expect_equal(detect_file_format("data.txt"), "unknown")
  # Case-insensitive file extension works too
  expect_equal(detect_file_format("data.GeoJSON"), "single")
  expect_equal(detect_file_format("data.SHP"), "shapefile")
})

test_that("detect_upload_format() detects a shapefile if .shp is present", {
  expect_equal(
    detect_upload_format(c("layer.shp", "layer.shx", "layer.dbf")),
    "shapefile"
  )
  # Works when .shp present even if not first in the list
  expect_equal(
    detect_upload_format(c("layer.dbf", "layer.shx", "layer.shp")),
    "shapefile"
  )
})

test_that("detect_upload_format() returns the correct format for a single file", {
  expect_equal(detect_upload_format("data.geojson"), "single")
  expect_equal(detect_upload_format("data.gpkg"), "multi")
  expect_equal(detect_upload_format("data.kml"), "single")
})

test_that("categorical_columns() correctly identifies categorical columns", {
  df <- data.frame(
    factor_col = factor(c("a", "b", "a", "c")),
    char_col = c("x", "y", "x", "z"),
    logical_col = c(TRUE, FALSE, TRUE, FALSE),
    num_high = 1:4,
    stringsAsFactors = FALSE
  )
  result <- categorical_columns(df, max_levels = 20, max_frac = 0.33)
  expect_true(result["factor_col"])
  expect_true(result["char_col"])
  expect_true(result["logical_col"])
})

test_that("categorical_columns() excludes unique identifiers", {
  df <- data.frame(
    id = 1:50,
    grp = rep(c("a", "b"), 25)
  )
  result <- categorical_columns(df, max_levels = 20, max_frac = 0.33)
  expect_false(result["id"])
  expect_true(result["grp"])
})

test_that("has_missing_values() detects NA values", {
  df <- data.frame(a = c(1, NA, 3), b = c(1, 2, 3))
  expect_true(has_missing_values(df, "a"))
  expect_false(has_missing_values(df, "b"))
})

test_that("%||% returns the left value if not NULL", {
  expect_equal(42L %||% 99L, 42L)
  expect_equal("hello" %||% "world", "hello")
})

test_that("%||% returns the right value if NULL", {
  expect_equal(NULL %||% 99L, 99L)
  expect_equal(NULL %||% "world", "world")
})

test_that("col2hex() correctly converts colors", {
  expect_equal(col2hex("white", 255), "#FFFFFFFF")
  expect_equal(col2hex("black", 255), "#000000FF")
  expect_equal(col2hex("red", 255), "#FF0000FF")
  # With alpha = 0 => fully transparent
  expect_equal(col2hex("red", 0), "#FF000000")
})

test_that("is_transparent() detects transparent colors", {
  expect_true(is_transparent("#FF000000")) # alpha = 0
  expect_false(is_transparent("#FF0000FF")) # alpha = 255
  expect_false(is_transparent("red"))
  expect_false(is_transparent(NULL))
  expect_false(is_transparent(NA))
})

test_that("arg_default() returns the default value of an argument", {
  fn <- function(x, y = 10, z = "hello") x + y
  expect_equal(arg_default(fn, "y"), 10)
  expect_equal(arg_default(fn, "z"), "hello")
  # Argument without a default value => NULL
  expect_null(arg_default(fn, "x"))
})

test_that("arg_default() throws an error if the argument does not exist", {
  fn <- function(x, y = 10) x
  expect_error(arg_default(fn, "z"), "does not exist in function")
})

test_that("get_optimal_map_size() calculates the width correctly", {
  # 27% of 1000 = 270 (< 280) => width = 1000 - 280 - 220 = 500
  expect_equal(get_optimal_map_size(browser_width = 1000), 500)
  # 27% of 2000 = 540 (between 280 and 460) => width = 2000 - 540 - 220 = 1240 => capped at 1200
  expect_equal(get_optimal_map_size(browser_width = 2000), 1200)
  # 27% of 500 = 135 (< 280) => width = 500 - 280 - 220 = 0 => capped at 400
  expect_equal(get_optimal_map_size(browser_width = 500), 400)
})

test_that("get_optimal_map_size() calculates the height correctly", {
  # 800 - 150 = 650
  expect_equal(get_optimal_map_size(browser_height = 800), 650)
  # 400 - 150 = 250 => capped at 400
  expect_equal(get_optimal_map_size(browser_height = 400), 400)
})

test_that("get_optimal_map_size() throws an error if both arguments are provided", {
  expect_error(
    get_optimal_map_size(browser_width = 1000, browser_height = 800),
    "Only one of"
  )
})

test_that("get_optimal_map_size() throws an error if no arguments are provided", {
  expect_error(
    get_optimal_map_size(),
    "At least one of"
  )
})

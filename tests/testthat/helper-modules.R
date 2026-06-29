# Helper: build a minimal i18n object that just returns the input string
mock_i18n <- function() {
  return(list(t = function(x) x))
}

# Helper: build a minimal sf POLYGON object for testing
make_sf_polygon <- function(name = "test") {
  return(
    sf::st_sf(
      data_name = name,
      geometry = sf::st_sfc(
        sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0))))
      )
    )
  )
}

# Helper: build a minimal layer list (as stored in state$layers)
make_layer <- function(id, data_name, type = "base") {
  return(list(
    id = id,
    data_name = data_name,
    type = type,
    type_geom = "POLYGON",
    options = list()
  ))
}

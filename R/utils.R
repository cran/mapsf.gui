#' List all sf datasets in a given environment
#' @noRd
list_sf_datasets <- function(env = .GlobalEnv) {
  objs <- ls(envir = env, all.names = TRUE)
  vals <- mget(objs, envir = env, inherits = FALSE, ifnotfound = list(NULL))
  keep <- vapply(vals, inherits, logical(1), "sf", USE.NAMES = TRUE)
  return(names(keep)[keep])
}

# Geometry types not yet supported by the application
UNSUPPORTED_GEOM_TYPES <- c(
  "LINESTRING",
  "MULTILINESTRING",
  "CIRCULARSTRING",
  "COMPOUNDCURVE",
  "MULTICURVE",
  "MULTISURFACE",
  "GEOMETRYCOLLECTION",
  "CURVEPOLYGON",
  "CURVE",
  "SURFACE",
  "POLYHEDRALSURFACE",
  "TIN",
  "TRIANGLE",
  "UNKNOWN"
)

#' Check whether a geometry type string contains only supported types.
#' @param geom_type Character scalar from paste(unique(st_geometry_type(...)))
#' @noRd
is_supported_geom_type <- function(geom_type) {
  types <- trimws(unlist(strsplit(geom_type, "/")))
  return(!any(types %in% UNSUPPORTED_GEOM_TYPES))
}

#' Collect metadata for all sf datasets in a given environment.
#' Returns a list of lists, one per sf object, with name, n_features,
#' n_vars, geom_type, crs_name, epsg and supported fields.
#' @noRd
list_sf_datasets_meta <- function(env = .GlobalEnv) {
  nms <- list_sf_datasets(env)
  if (length(nms) == 0) {
    return(list())
  }
  result <- lapply(nms, function(nm) {
    obj <- get(nm, envir = env)
    crs <- sf::st_crs(obj, parameters = TRUE)
    crs_name <- if (!is.na(crs$Name) && !is.null(crs$Name)) {
      crs$Name
    } else if (!is.null(crs$srid) && !is.na(crs$srid)) {
      crs$srid
    } else {
      "Unknown"
    }
    epsg <- crs$epsg
    geom_type <- unique(as.character(sf::st_geometry_type(obj)))
    geom_type <- paste(geom_type, collapse = "/")
    n_vars <- ncol(sf::st_drop_geometry(obj))
    return(list(
      name = nm,
      n_features = nrow(obj),
      n_vars = n_vars,
      geom_type = geom_type,
      crs_name = crs_name,
      epsg = if (is.na(epsg)) NA_integer_ else as.integer(epsg),
      supported = is_supported_geom_type(geom_type)
    ))
  })
  names(result) <- nms
  return(result)
}

#' Returns one of "single", "multi", "shapefile", or "unknown".
#' @noRd
detect_file_format <- function(filename) {
  ext <- tolower(tools::file_ext(filename))
  switch(
    ext,
    geojson = ,
    json = ,
    kml = ,
    gml = "single",
    gpkg = "multi",
    shp = "shapefile",
    "unknown"
  )
}

#' Detect the format of an upload from a vector of filenames.
#' For shapefiles, the user may upload multiple files in any order;
#' this function checks the full set of names.
#' @param filenames Character vector of uploaded file names
#' @noRd
detect_upload_format <- function(filenames) {
  exts <- tolower(tools::file_ext(filenames))
  if ("shp" %in% exts) {
    return("shapefile")
  }
  return(detect_file_format(filenames[1]))
}

#' Copy uploaded shapefile components to a temp directory and return
#' the path to the .shp file. Stops with a user-facing message if
#' mandatory sidecar files (.shx, .dbf) are missing from the upload.
#' @param files_df data.frame from input$upload_file (name, datapath columns)
#' @noRd
resolve_shapefile_path <- function(files_df) {
  exts <- tolower(tools::file_ext(files_df$name))
  if (!all(c("shx", "dbf") %in% exts)) {
    stop(
      "Mandatory sidecar files are missing. ",
      "Please upload the .shp, .shx and .dbf files together."
    )
  }
  tmp <- tempfile()
  dir.create(tmp)
  base <- tools::file_path_sans_ext(files_df$name[exts == "shp"])
  for (i in seq_len(nrow(files_df))) {
    ext_i <- tools::file_ext(files_df$name[i])
    file.copy(files_df$datapath[i], file.path(tmp, paste0(base, ".", ext_i)))
  }
  return(file.path(tmp, paste0(base, ".shp")))
}

#' Copy uploaded singe file (GeoJSON, GeoPackage, etc.) to a temp directory,
#' rename it with it's original file name, and return
#' the path to the actual file.
#' @param files_df data.frame from input$upload_file (name, datapath columns)
#' @noRd
resolve_singlefile_path <- function(file_df) {
  tmp <- tempfile()
  dir.create(tmp)
  fp <- file.path(tmp, file_df$name[1])
  file.copy(file_df$datapath[1], fp)
  return(fp)
}

#' Read layer metadata from a file without loading geometries.
#' Returns a named list of lists with the same structure as
#' list_sf_datasets_meta(): name, key, n_features, n_vars, geom_type,
#' crs_name, epsg. The key field is the safe R variable name used
#' when importing (prefixed with file_base for multi-layer formats).
#' @param path Resolved file path
#' @param file_base Base name (without extension) of the source file
#' @noRd
read_file_layers_meta <- function(path, file_base) {
  layers_info <- sf::st_layers(path)
  nms <- layers_info$name
  types <- vapply(
    layers_info$geomtype,
    function(g) {
      paste(g, collapse = "/")
    },
    character(1)
  )
  feats <- layers_info$features

  result <- vector("list", length(nms))
  for (i in seq_along(nms)) {
    nm <- nms[i]
    schema <- tryCatch(
      sf::st_read(path, layer = nm, quiet = TRUE),
      error = function(e) NULL
    )
    n_vars <- if (!is.null(schema)) {
      ncol(sf::st_drop_geometry(schema))
    } else {
      NA_integer_
    }
    crs <- if (!is.null(schema)) {
      sf::st_crs(schema, parameters = TRUE)
    } else {
      sf::st_crs(NA)
    }
    crs_name <- if (!is.null(crs$Name) && !is.na(crs$Name)) {
      crs$Name
    } else if (!is.null(crs$srid) && !is.na(crs$srid)) {
      crs$srid
    } else {
      "Unknown"
    }
    epsg <- crs$epsg
    # Build a collision-safe key for multi-layer formats
    key <- if (length(nms) > 1) {
      make.names(paste0(file_base, "_", nm))
    } else {
      make.names(file_base) # or directly nm ?
    }

    geom_type <- if (!is.null(schema)) {
      paste(unique(as.character(sf::st_geometry_type(schema))), collapse = "/")
    } else {
      "UNKNOWN"
    }

    result[[i]] <- list(
      name = nm,
      key = key,
      n_features = as.integer(feats[i]),
      n_vars = as.integer(n_vars),
      geom_type = geom_type,
      crs_name = crs_name,
      epsg = if (is.na(epsg)) NA_integer_ else as.integer(epsg),
      supported = is_supported_geom_type(geom_type)
    )
  }
  names(result) <- nms
  return(result)
}

#' Identify categorical columns in a data frame with the following rules:
#' - Include factor, character, logical.
#' - Include low cardinality numeric variables
#'   (e.g., ≤ 20 non-NA modalities and ≤ 33% of the number of observations).
#' - Avoid classifying unique identifiers as categorical
#'   (if n_distinct is close to n, discard).
#' @noRd
categorical_columns <- function(df, max_levels = 20, max_frac = 0.33) {
  n <- nrow(df)
  return(sapply(names(df), function(nm) {
    x <- df[[nm]]
    k <- length(unique(x[!is.na(x)]))
    is_factor_like <- is.factor(x) || is.character(x) || is.logical(x)
    is_num_low_card <- is.numeric(x) && k <= max_levels && k <= n * max_frac
    is_unique_id <- k == n
    !is_unique_id && (is_factor_like || is_num_low_card)
  }))
}

#' Detect if a given column of a given data.frame has missing values
#' @noRd
has_missing_values <- function(df, col) {
  return(any(is.na(df[[col]])))
}

#' Null coalescing operator
#' @noRd
`%||%` <- function(x, y) if (!is.null(x)) x else y

#' Convert color name to hex with alpha
#' @noRd
col2hex <- function(col, alpha) {
  grDevices::rgb(t(grDevices::col2rgb(col)), alpha = alpha, maxColorValue = 255)
}

#' Extract three colors from each mapsf theme
#' @noRd
theme_colors <- function() {
  themes <- get_themes_names()

  cols <- lapply(themes, function(th) {
    t <- mapsf::mf_theme(x = th)
    return(c(
      col2hex(t$background),
      col2hex(t$foreground),
      col2hex(t$highlight)
    ))
  })
  # Since mf_theme sets the theme globally, reset to "base"
  mapsf::mf_theme(x = "base")

  names(cols) <- themes
  return(cols)
}

#' Compute height (or width) of the map based
#' on the width/height ratio of an sf object
#' and a given width (or height).
#' @param state State object
#' @param which One of "width" or "height", the dimension to compute based on the other one
#' @return The computed dimension (width or height) in pixels
#' @noRd
compute_dimension <- function(
  state,
  which
) {
  if (which == "height") {
    v <- attr(state, "settings")$computed_dimensions$height
  } else if (which == "width") {
    v <- attr(state, "settings")$computed_dimensions$width
  }
  return(v)
}

portrayal_types <- c(
  "base",
  "choro",
  "prop",
  "typo",
  "grad",
  "symb",
  "prop_choro",
  "prop_typo",
  "symb_choro"
)

legend_positions <- c(
  "topright",
  "topleft",
  "bottomright",
  "bottomleft",
  "interactive"
)

prepare_translated_choices <- function(choices, i18n) {
  translated_names <- vapply(
    names(choices),
    function(x) i18n$t(x),
    character(1)
  )
  names(choices) <- translated_names
  return(choices)
}

pch_types <- list(
  "Circle (pch = 21)" = 21,
  "Square (pch = 22)" = 22,
  "Diamond (pch = 23)" = 23,
  "Triangle, upward-pointing (pch = 24)" = 24,
  "Triangle, downward-pointing (pch = 25)" = 25
)

prepare_pch_types <- function(i18n) {
  return(prepare_translated_choices(pch_types, i18n))
}

lty_types <- list(
  "Solid (lty = 1)" = 1,
  "Dashed (lty = 2)" = 2,
  "Dotted (lty = 3)" = 3,
  "Dotdash (lty = 4)" = 4,
  "Longdash (lty = 5)" = 5,
  "Twodash (lty = 6)" = 6
)

prepare_lty_types <- function(i18n) {
  return(prepare_translated_choices(lty_types, i18n))
}

text_line_type <- list(
  "No line (line = 0)" = 0,
  "Straight line (line = 1)" = 1,
  "Line with an angle (line = 2)" = 2,
  "Curved line (line = 3)" = 3
)

prepare_text_line_type <- function(i18n) {
  return(prepare_translated_choices(text_line_type, i18n))
}

dimension_mode_choices <- list(
  "Define width, obtain optimal height" = "define_width",
  "Define height, obtain optimal width" = "define_height",
  "Define both width and height" = "define_both"
)

prepare_dimension_mode_choices <- function(i18n) {
  return(prepare_translated_choices(dimension_mode_choices, i18n))
}

classification_methods <- c(
  "quantile",
  "equal",
  "msd",
  "ckmeans",
  "geom",
  "Q6"
)

classification_no_k <- c(
  "q6",
  "Q6",
  "msd"
)

get_coords_in_map_units <- function(click, state) {
  current_map_extent <- attr(state, "settings")$current_map_extent
  mapsf_env <- attr(state, "settings")$mapsf_env

  mapx1 <- current_map_extent[1]
  mapx2 <- current_map_extent[2]
  mapy1 <- current_map_extent[3]
  mapy2 <- current_map_extent[4]

  mapxdist <- mapx2 - mapx1
  mapydist <- mapy1 - mapy2

  ratiox <- click$x /
    if (is.null(state$export$width)) {
      compute_dimension(state, "width")
    } else {
      state$export$width
    }
  ratioy <- click$y /
    if (is.null(state$export$height)) {
      compute_dimension(state, "height")
    } else {
      state$export$height
    }

  posxmap <- mapx1 + (mapxdist * ratiox)
  posymap <- mapy2 + (mapydist * ratioy)
  return(c(posxmap, posymap))
}

get_geom_type <- function(layer) {
  return(
    sub(
      "MULTI",
      "",
      as.character(sf::st_geometry_type(layer, by_geometry = FALSE))
    )
  )
}

#' Get the default value of a function argument
#' @param fn A function
#' @param arg The name of the argument to get the default value for
#' @return The default value of the argument, or NULL if it does not have one
#' @noRd
arg_default <- function(fn, arg) {
  # TODO: being careful because if a function we test changes its arguments,
  # this might break our code.
  fmls <- formals(fn)
  if (!arg %in% names(fmls)) {
    stop(sprintf(
      "Argument '%s' does not exist in function '%s'.",
      arg,
      deparse(substitute(fn))
    ))
  }
  if (identical(fmls[[arg]], quote(expr = ))) {
    return(NULL)
  }
  return(eval(fmls[[arg]]))
}

#' Compute optimal map size based on the browser window size,
#' taking into account the layout of the app
#' @param browser_width The width of the page in the web browser
#' @param browser_height The height of the page in the web browser
#' @return The widht or the height of the map
#' @noRd
get_optimal_map_size <- function(browser_width, browser_height) {
  if (missing(browser_width) && missing(browser_height)) {
    stop(
      "At least one of 'browser_width' or 'browser_height' must be provided."
    )
  }
  if (!missing(browser_width) && !missing(browser_height)) {
    stop(
      "Only one of 'browser_width' or 'browser_height' should be provided, not both."
    )
  }
  if (missing(browser_height)) {
    # We have the width of the page and want to compute the width of the map
    # Remove the size of the left menu (min-width: 280px; width: 27%; max-width: 460px)
    # plus some margin so the map is not resized
    pct_size <- browser_width * 0.27
    if (pct_size < 280) {
      width <- browser_width - 280
    } else if (pct_size > 460) {
      width <- browser_width - 460
    } else {
      width <- browser_width - round(pct_size)
    }
    width <- width - 220
    if (width < 400) {
      width <- 400
    } else if (width > 1200) {
      width <- 1200
    }
    return(round(width, -1))
  }
  if (missing(browser_width)) {
    # We have the height of the page and want to compute the height of the map
    # Remove the size of the header bar and footer bar + some margins
    height <- browser_height - 150
    if (height < 400) {
      height <- 400
    }
    return(round(height, -1))
  }
}

get_theme_value <- function(theme, element, value) {
  curr_theme <- mapsf::mf_theme()
  t <- mapsf::mf_theme(x = theme)
  mapsf::mf_theme(x = curr_theme)
  v <- if (missing(value)) {
    t[[element]]
  } else {
    t[[paste0(element, "_", value)]]
  }
  return(v)
}

get_themes_names <- function() {
  return(c(
    'base',
    'grey',
    'sol_light',
    'sol_dark',
    'mint',
    'dracula',
    'rzine',
    'pistachio'
  ))
}

make_content_tooltip <- function(value, is_default = FALSE, quote = FALSE) {
  v <- if (quote) {
    paste0("\"", value, "\"")
  } else {
    as.character(value)
  }
  return(
    if (is_default) {
      paste0(v, " <i>(default)</i>")
    } else {
      v
    }
  )
}

update_tooltip <- function(
  ns,
  context,
  property_name,
  value,
  delay = 0,
  cpn = NULL
) {
  selector <- paste(context, property_name, "tooltip", sep = "_")
  if (is.null(value)) {
    shinyjs::runjs(sprintf(
      "setTimeout(() => { document.getElementById('%s').innerHTML = '<b>%s</b>'; }, %d)",
      ns(selector),
      if (!is.null(cpn)) cpn else property_name,
      delay
    ))
  } else {
    shinyjs::runjs(sprintf(
      "setTimeout(() => { document.getElementById('%s').innerHTML = '<b>%s</b> = %s'; }, %d)",
      ns(selector),
      if (!is.null(cpn)) cpn else property_name,
      value,
      delay
    ))
  }
}

# Variant of update_tooltip for portrayal panel
# (actually it just swaps context and property_name in the selector
# construction... but it was too much work to rename all the tooltips
# in the portrayal panel when writing it, so here we are...)
update_tooltip_portrayal <- function(
  ns,
  context,
  property_name,
  value,
  delay = 0,
  cpn = NULL
) {
  selector <- paste(property_name, context, "tooltip", sep = "_")
  if (is.null(value)) {
    shinyjs::runjs(sprintf(
      "setTimeout(() => { document.getElementById('%s').innerHTML = '<b>%s</b>'; }, %d)",
      ns(selector),
      if (!is.null(cpn)) cpn else property_name,
      delay
    ))
  } else {
    shinyjs::runjs(sprintf(
      "setTimeout(() => { document.getElementById('%s').innerHTML = '<b>%s</b> = %s'; }, %d)",
      ns(selector),
      if (!is.null(cpn)) cpn else property_name,
      value,
      delay
    ))
  }
}

#' Check if a color is fully transparent (alpha = 0)
#' @param col A color in any format accepted by col2rgb (e.g., "#RRGGBB", "red", etc.)
#' @return TRUE if the color is fully transparent, FALSE otherwise
#' @noRd
is_transparent <- function(col) {
  if (is.null(col) || is.na(col)) {
    return(FALSE)
  }
  rgb <- tryCatch(grDevices::col2rgb(col, alpha = TRUE), error = function(e) {
    NULL
  })
  if (is.null(rgb)) {
    return(FALSE)
  }
  alpha <- rgb[4, ] / 255
  return(all(alpha == 0))
}

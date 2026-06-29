#' Create a new layer configuration
#' @param id Unique identifier for the layer
#' @param data_name Name of the dataset (key in data_list)
#' @param type_geom Geometry type of the dataset (e.g., "POINT", "POLYGON") to adapt options accordingly
#' @param options Named list of portrayal options
#' @return A list representing a single layer configuration
#' @noRd
new_layer <- function(
  id = NULL,
  data_name,
  type_geom = NULL,
  options = list()
) {
  if (is.null(id)) {
    id <- paste0(
      "layer_",
      format(Sys.time(), "%H%M%S"),
      "_",
      sample.int(1e4, 1)
    )
  }

  return(
    list(
      id = id,
      data_name = data_name,
      type = 'base',
      type_geom = type_geom,
      options = options
    )
  )
}

#' Convert a list of layer configurations to mapsf steps
#' @param layers A list of layer configurations (as returned by new_layer)
#' @param name_extent_layer The name of the layer to use for map centering and extent
#' @param expandBB A numeric vector of length 4 with the values to expand the bounding box
#' @return A list of steps suitable for run_state / build_script
#' @noRd
layers_to_steps <- function(layers, name_extent_layer, expandBB) {
  # Is the name of the extent layer different from the name of the first layer ?
  # If so, we need to add an "extent" argument to the first layer's step,
  # with the appropriate dataset name
  extent_layer <- if (!is.null(name_extent_layer)) {
    if (length(layers) > 0 && layers[[1]]$data_name != name_extent_layer) {
      as.symbol(name_extent_layer)
    } else {
      NULL
    }
  } else {
    NULL
  }

  steps <- list()
  i <- 1

  for (layer in layers) {
    layer_sym <- as.symbol(layer$data_name)
    opts <- layer$options

    # Draw the shadow first
    if (!is.null(layer$shadow)) {
      args = utils::modifyList(
        list(x = layer_sym),
        prepare_shadow_option(layer$shadow, add = i > 1)
      )
      steps <- c(steps, list(list(
        fun = "mf_shadow",
        args = args,
        kind = "layer"
      )))

      if (i == 1 && !is.null(extent_layer)) {
        steps[[1]]$args$extent <- extent_layer
      }

      i <- i + 1
    }

    # Draw the layer with mf_map and the appropriate options
    if (layer$type == "base") {
      steps <- c(steps, list(list(
        fun = "mf_map",
        args = list(
          x = layer_sym,
          col = if (is_transparent(opts$col)) NA else opts$col,
          border = if (opts$lwd == 0 || is_transparent(opts$border)) NA else opts$border,
          lwd = if (opts$lwd == arg_default(mapsf::mf_base, "lwd")) NULL else if (opts$lwd == 0) NULL else opts$lwd,
          alpha = if (is.null(opts$alpha) || opts$alpha == 1) NULL else opts$alpha,
          pch = opts$pch,
          cex = opts$cex,
          add = if (i != 1) TRUE
        ),
        kind = "layer",
        hidden = layer$hidden
      )))
    } else if (layer$type == "choro") {
      steps <- c(steps, list(list(
        fun = "mf_map",
        args = list(
          x = layer_sym,
          var = layer$var,
          type = "choro",
          nbreaks = opts$k,
          breaks = opts$breaks,
          pal = opts$pal,
          rev = if (opts$rev != arg_default(mapsf::mf_choro, "rev")) TRUE,
          pch = opts$pch,
          cex = opts$cex,
          lwd = if (opts$lwd == arg_default(mapsf::mf_choro, "lwd")) NULL else if (opts$lwd == 0) NULL else opts$lwd,
          col_na = if (is.null(opts$col_na) || opts$col_na == arg_default(mapsf::mf_choro, "col_na")) NULL else if (is_transparent(opts$col_na)) NA else opts$col_na,
          alpha = if (is.null(opts$alpha) || opts$alpha == 1) NULL else opts$alpha,
          border = if (opts$lwd == 0 || is_transparent(opts$border)) NA else opts$border,
          leg_pos = transform_string_vector(opts$leg_pos),
          leg_title = opts$leg_title,
          leg_val_rnd = if (opts$leg_val_rnd != arg_default(mapsf::mf_choro, "leg_val_rnd")) opts$leg_val_rnd else NULL,
          leg_val_dec = if (opts$leg_val_dec != arg_default(mapsf::mf_choro, "leg_val_dec")) opts$leg_val_dec else NULL,
          leg_val_big = if (opts$leg_val_big != arg_default(mapsf::mf_choro, "leg_val_big")) opts$leg_val_big else NULL,
          leg_no_data = if (opts$leg_no_data == arg_default(mapsf::mf_choro, "leg_no_data")) NULL else opts$leg_no_data,
          leg_frame = if (opts$leg_frame == arg_default(mapsf::mf_choro, "leg_frame")) NULL else opts$leg_frame,
          add = if (i != 1) TRUE
        ),
        kind = "layer",
        hidden = layer$hidden
      )))
    } else if (layer$type == "prop") {
      steps <- c(steps, list(
        list(
          fun = "mf_map",
          args = list(
            x = layer_sym,
            var = layer$var,
            type = "prop",
            symbol = if(opts$symbol == arg_default(mapsf::mf_prop, "symbol")) NULL else opts$symbol,
            inches = if (opts$inches == arg_default(mapsf::mf_prop, "inches")) NULL else opts$inches,
            lwd = if (opts$lwd == arg_default(mapsf::mf_prop, "lwd")) NULL else if (opts$lwd == 0) NULL else opts$lwd,
            alpha = if (is.null(opts$alpha) || opts$alpha == 1) NULL else opts$alpha,
            col = if (is_transparent(opts$col)) NA else opts$col,
            border = if (opts$lwd == 0 || is_transparent(opts$border)) NA else opts$border,
            leg_pos = transform_string_vector(opts$leg_pos),
            leg_title = opts$leg_title,
            leg_val_rnd = if (opts$leg_val_rnd != arg_default(mapsf::mf_prop, "leg_val_rnd")) opts$leg_val_rnd else NULL,
            leg_val_dec = if (opts$leg_val_dec != arg_default(mapsf::mf_prop, "leg_val_dec")) opts$leg_val_dec else NULL,
            leg_val_big = if (opts$leg_val_big != arg_default(mapsf::mf_prop, "leg_val_big")) opts$leg_val_big else NULL,
            leg_frame = if (opts$leg_frame == arg_default(mapsf::mf_prop, "leg_frame")) NULL else opts$leg_frame,
            add = if (i != 1) TRUE else FALSE
          ),
          kind = "layer",
          hidden = layer$hidden
        )
      ))
    } else if (layer$type == "typo") {
      steps <- c(steps, list(list(
        fun = "mf_map",
        args = list(
          x = layer_sym,
          var = layer$var,
          type = "typo",
          pal = opts$pal,
          rev = if (opts$rev != arg_default(mapsf::mf_typo, "rev")) TRUE,
          pch = opts$pch,
          cex = opts$cex,
          lwd = if (opts$lwd == arg_default(mapsf::mf_typo, "lwd")) NULL else if (opts$lwd == 0) NULL else opts$lwd,
          col_na = if (is.null(opts$col_na) || opts$col_na == arg_default(mapsf::mf_typo, "col_na")) NULL else if (is_transparent(opts$col_na)) NA else opts$col_na,
          alpha = if (is.null(opts$alpha) || opts$alpha == 1) NULL else opts$alpha,
          border = if (opts$lwd == 0 || is_transparent(opts$border)) NA else opts$border,
          leg_pos = transform_string_vector(opts$leg_pos),
          leg_title = opts$leg_title,
          leg_no_data = if (opts$leg_no_data == arg_default(mapsf::mf_typo, "leg_no_data")) NULL else opts$leg_no_data,
          leg_frame = if (opts$leg_frame == arg_default(mapsf::mf_typo, "leg_frame")) NULL else opts$leg_frame,
          add = if (i != 1) TRUE
        ),
        kind = "layer",
        hidden = layer$hidden
      )))
    } else if (layer$type == "grad") {
      steps <- c(steps, list(list(
        fun = "mf_map",
        args = list(
          x = layer_sym,
          var = layer$var,
          type = "grad",
          pch = opts$pch,
          nbreaks = opts$k,
          breaks = opts$breaks,
          # lwd = if (opts$lwd == arg_default(mapsf::mf_grad, "lwd")) NULL else if (opts$lwd == 0) NULL else opts$lwd,
          lwd = opts$lwd,
          alpha = if (is.null(opts$alpha) || opts$alpha == 1) NULL else opts$alpha,
          col = if (is_transparent(opts$col)) NA else opts$col,
          border = if (opts$lwd == 0 || is_transparent(opts$border)) NA else opts$border,
          leg_pos = transform_string_vector(opts$leg_pos),
          leg_title = opts$leg_title,
          leg_val_rnd = if (opts$leg_val_rnd != arg_default(mapsf::mf_grad, "leg_val_rnd")) opts$leg_val_rnd else NULL,
          leg_val_dec = if (opts$leg_val_dec != arg_default(mapsf::mf_grad, "leg_val_dec")) opts$leg_val_dec else NULL,
          leg_val_big = if (opts$leg_val_big != arg_default(mapsf::mf_grad, "leg_val_big")) opts$leg_val_big else NULL,
          leg_frame = if (opts$leg_frame == arg_default(mapsf::mf_grad, "leg_frame")) NULL else opts$leg_frame,
          add = if (i != 1) TRUE else FALSE
        ),
        kind = "layer",
        hidden = layer$hidden
      )))
    } else if (layer$type == "symb") {
      steps <- c(steps, list(list(
        fun = "mf_map",
        args = list(
          x = layer_sym,
          var = layer$var,
          type = "symb",
          pch = opts$pch,
          cex = opts$cex,
          pal = opts$pal,
          rev = if (opts$rev != arg_default(mapsf::mf_symb, "rev")) TRUE,
          lwd = if (opts$lwd == arg_default(mapsf::mf_symb, "lwd")) NULL else if (opts$lwd == 0) NULL else opts$lwd,
          col_na = if (is.null(opts$col_na) || opts$col_na == arg_default(mapsf::mf_symb, "col_na")) NULL else if (is_transparent(opts$col_na)) NA else opts$col_na,
          pch_na = if (is.null(opts$pch_na) || opts$pch_na == arg_default(mapsf::mf_symb, "pch_na")) NULL else opts$pch_na,
          cex_na = if (is.null(opts$cex_na) || opts$cex_na == arg_default(mapsf::mf_symb, "cex_na")) NULL else opts$cex_na,
          alpha = if (is.null(opts$alpha) || opts$alpha == 1) NULL else opts$alpha,
          border = if (opts$lwd == 0 || is_transparent(opts$border)) NA else opts$border,
          leg_pos = transform_string_vector(opts$leg_pos),
          leg_title = opts$leg_title,
          leg_no_data = if (opts$leg_no_data == arg_default(mapsf::mf_symb, "leg_no_data")) NULL else opts$leg_no_data,
          leg_frame = if (opts$leg_frame == arg_default(mapsf::mf_symb, "leg_frame")) NULL else opts$leg_frame,
          add = if (i != 1) TRUE else FALSE
        ),
        kind = "layer",
        hidden = layer$hidden
      )))
    } else if (layer$type == "prop_choro") {
      steps <- c(steps, list(list(
        fun = "mf_map",
        args = list(
          x = layer_sym,
          var = layer$var,
          type = "prop_choro",
          symbol = if (opts$symbol == arg_default(mapsf::mf_prop_choro, "symbol")) NULL else opts$symbol,
          inches = if (opts$inches == arg_default(mapsf::mf_prop_choro, "inches")) NULL else opts$inches,
          nbreaks = opts$k,
          breaks = opts$breaks,
          pal = opts$pal,
          rev = if (opts$rev != arg_default(mapsf::mf_prop_choro, "rev")) TRUE,
          lwd = if (opts$lwd == arg_default(mapsf::mf_prop_choro, "lwd")) NULL else if (opts$lwd == 0) NULL else opts$lwd,
          alpha = if (is.null(opts$alpha) || opts$alpha == 1) NULL else opts$alpha,
          border = if (opts$lwd == 0 || is_transparent(opts$border)) NA else opts$border,
          leg_pos = transform_string_vector(opts$leg_pos),
          leg_title = opts$leg_title,
          leg_val_rnd = if (identical(opts$leg_val_rnd, arg_default(mapsf::mf_prop_choro, "leg_val_rnd"))) NULL else opts$leg_val_rnd,
          leg_val_dec = if (opts$leg_val_dec != arg_default(mapsf::mf_prop_choro, "leg_val_dec")) opts$leg_val_dec else NULL,
          leg_val_big = if (opts$leg_val_big != arg_default(mapsf::mf_prop_choro, "leg_val_big")) opts$leg_val_big else NULL,
          leg_no_data = if (opts$leg_no_data == arg_default(mapsf::mf_prop_choro, "leg_no_data")) NULL else opts$leg_no_data,
          leg_frame = if (identical(opts$leg_frame, arg_default(mapsf::mf_prop_choro, "leg_frame"))) NULL else opts$leg_frame,
          add = if (i != 1) TRUE else FALSE
        ),
        kind = "layer",
        hidden = layer$hidden
      )))
    } else if (layer$type == "prop_typo") {
      steps <- c(steps, list(list(
        fun = "mf_map",
        args = list(
          x = layer_sym,
          var = layer$var,
          type = "prop_typo",
          symbol = if (opts$symbol == arg_default(mapsf::mf_prop_typo, "symbol")) NULL else opts$symbol,
          inches = if (opts$inches == arg_default(mapsf::mf_prop_typo, "inches")) NULL else opts$inches,
          pal = opts$pal,
          rev = if (opts$rev != arg_default(mapsf::mf_prop_typo, "rev")) TRUE,
          lwd = if (opts$lwd == arg_default(mapsf::mf_prop_typo, "lwd")) NULL else if (opts$lwd == 0) NULL else opts$lwd,
          col_na = if (is.null(opts$col_na) || opts$col_na == arg_default(mapsf::mf_prop_typo, "col_na")) NULL else if (is_transparent(opts$col_na)) NA else opts$col_na,
          alpha = if (is.null(opts$alpha) || opts$alpha == 1) NULL else opts$alpha,
          border = if (opts$lwd == 0 || is_transparent(opts$border)) NA else opts$border,
          leg_pos = transform_string_vector(opts$leg_pos),
          leg_title = opts$leg_title,
          leg_val_dec = if (opts$leg_val_dec != arg_default(mapsf::mf_prop_typo, "leg_val_dec")) opts$leg_val_dec else NULL,
          leg_val_big = if (opts$leg_val_big != arg_default(mapsf::mf_prop_typo, "leg_val_big")) opts$leg_val_big else NULL,
          leg_no_data = if (opts$leg_no_data == arg_default(mapsf::mf_prop_typo, "leg_no_data")) NULL else opts$leg_no_data,
          leg_frame = if (identical(opts$leg_frame, arg_default(mapsf::mf_prop_typo, "leg_frame"))) NULL else opts$leg_frame,
          add = if (i != 1) TRUE else FALSE
        ),
        kind = "layer",
        hidden = layer$hidden
      )))
    } else if (layer$type == "symb_choro") {
      steps <- c(steps, list(list(
        fun = "mf_map",
        args = list(
          x = layer_sym,
          var = layer$var,
          type = "symb_choro",
          pch = opts$pch,
          # cex = opts$cex,
          lwd = if (opts$lwd == arg_default(mapsf::mf_symb_choro, "lwd")) NULL else if (opts$lwd == 0) NULL else opts$lwd,
          # border = opts$border,
          # val_order = opts$val_order,
          pal = opts$pal,
          rev = opts$rev,
          breaks = opts$breaks,
          nbreaks = opts$k,
          # pch_na = if (opts$pch_na == arg_default(mapsf::mf_symb_choro, "pch_na")) NULL else opts$pch_na,
          # cex_na = if (opts$cex_na == arg_default(mapsf::mf_symb_choro, "cex_na")) NULL else opts$cex_na,
          # col_na = if (is.null(opts$col_na) || opts$col_na == arg_default(mapsf::mf_symb_choro, "col_na")) NULL else if (is_transparent(opts$col_na)) NA else opts$col_na,
          alpha = if (is.null(opts$alpha) || opts$alpha == 1) NULL else opts$alpha,
          leg_pos = transform_string_vector(opts$leg_pos),
          leg_title = opts$leg_title,
          leg_val_rnd = if (identical(opts$leg_val_rnd, arg_default(mapsf::mf_symb_choro, "leg_val_rnd"))) NULL else opts$leg_val_rnd,
          leg_val_dec = if (opts$leg_val_dec != arg_default(mapsf::mf_symb_choro, "leg_val_dec")) opts$leg_val_dec else NULL,
          leg_val_big = if (opts$leg_val_big != arg_default(mapsf::mf_symb_choro, "leg_val_big")) opts$leg_val_big else NULL,
          leg_frame = if (identical(opts$leg_frame, arg_default(mapsf::mf_symb_choro, "leg_frame"))) NULL else opts$leg_frame,
          add = if (i != 1) TRUE else FALSE
        ),
        kind = "layer",
        hidden = layer$hidden
      )))
    } else if (layer$type == "label") {
      steps <- c(steps, list(list(
        fun = "mf_label",
        args = list(
          x = layer_sym,
          var = layer$var,
          col = opts$col,
          cex = opts$cex,
          overlap = opts$overlap,
          add = if (i != 1) TRUE else FALSE
        ),
        kind = "layer",
        hidden = layer$hidden
      )))
    }

    if (i == 1 && !is.null(extent_layer)) {
      steps[[1]]$args$extent <- extent_layer
    }
    if (i == 1 && !is.null(expandBB) && !all(expandBB == c(0, 0, 0, 0))) {
      steps[[1]]$args$expandBB <- expandBB
    }
    i <- i + 1
  }
  steps
}

#' Initialize the state object
#' @return A \code{shiny::reactiveValues} object representing the state
#'         for a mapsf.gui session
#' @noRd
init_state <- function(mapsf_env, width = 700) {
  state <- shiny::reactiveValues(
    # List of datasets that have been loaded from files in the UI
    data_ext = list(),

    # List of datasets that have been loaded from the user environnement
    data_env = list(),

    # Ordered list of layer configurations (each element from new_layer())
    layers = list(),

    # Theme information
    theme = list(x = "base"),

    # Title
    title = list(),

    # Credits
    credits = list(),

    # List of text annotations (each element: list(id, x, txt, pos))
    texts = list(),

    # Map elements (north arrow, scale bar, annotation, etc.)
    map_elements = list(
      arrow = list(
        use = FALSE,
        pos = "topleft"
      ),
      scale = list(
        use = FALSE,
        pos = "bottomright"
      )
    ),

    # Settings for export
    export = list(
      x = NULL,
      filename = paste0("map_", Sys.Date()),
      strategy = "define_width",
      width = width,
      height = NULL,
      expandBB = c(0, 0, 0, 0),
      res = 96,
      device = "png"
    ),
  )

  env <- new.env(parent = emptyenv())
  env$current_map_extent <- c(0, 0, 0, 0)
  env$mapsf_env <- mapsf_env
  attr(state, "settings") <- env

  return(state)
}

#' Drop NULL elements from a list
#' @param x A list
#' @return The list without NULL elements
#' @noRd
drop_nulls <- function(x) x[!vapply(x, is.null, logical(1L))]

#' Transform export step to be suitable for code generation
#' @param x A list representing the export step
#' @param convert_units Whether to convert width and height from pixels to inches for SVG export
#' @return A cleaned list
#' @noRd
clean_exp_step <- function(x, convert_units = TRUE) {
  if (convert_units && x$device == "svg") {
    # Convert width and height from pixels to inches for SVG export,
    # since mf_svg expects inches
    x$width <- if (is.null(x$width)) NULL else x$width / 96
    x$height <- if (is.null(x$height)) NULL else x$height / 96
    x$res <- NULL
  } else {
    # We convert to numeric to avoid having values like "800L" in the generated code
    # (shiny's sliderInput returns numeric values as integers when step is an integer)
    x$width <- if (is.null(x$width)) NULL else as.numeric(x$width)
    x$height <- if (is.null(x$height)) NULL else as.numeric(x$height)
    x$res <- as.numeric(x$res)
  }
  x$filename <- paste0(x$filename, ".", x$device)
  if (
    x$expandBB[1] == 0 &&
      x$expandBB[2] == 0 &&
      x$expandBB[3] == 0 &&
      x$expandBB[4] == 0
  ) {
    x$expandBB <- NULL
  }
  x$device <- NULL
  x$strategy <- NULL
  # Ensure arguments are in the order x, filename, width or height, expandBB, then the rest...
  x <- c(
    list(
      x = x$x,
      filename = x$filename,
      width = x$width,
      height = x$height,
      expandBB = x$expandBB
    ),
    x[setdiff(names(x), c("x", "filename", "width", "height", "expandBB"))]
  )
  return(drop_nulls(x))
}

#' Transform a string representing a vector (e.g., "c(1, 2)") into an actual R vector.
#' This is used to handle the "interactive" position choice for map elements,
#' which is stored as a string in the state but needs to be converted to a numeric
#' vector when generating the code or running the state.
#' @param vec_str A character string
#' @return The corresponding vector, or the unaltered string
#' @noRd
transform_string_vector <- function(vec_str) {
  if (startsWith(vec_str, "c(") && endsWith(vec_str, ")")) {
    return(eval(parse(text = vec_str)))
  }
  return(vec_str)
}

prepare_shadow_option <- function(opts, add) {
  return(
    drop_nulls(
      utils::modifyList(
        opts,
        list(
          cex = if (opts$cex == arg_default(mapsf::mf_shadow, "cex")) {
            NULL
          } else {
            opts$cex
          },
          add = if (add) TRUE else NULL
        )
      )
    )
  )
}

prepare_title_options <- function(opts, theme) {
  # - Replace value that are equal to defaults with NULL,
  #   to avoid cluttering the generated code with default values
  # - Cast to numeric to avoid having values like "2L" in the generated code
  # - Ensure arguments are in the order txt, pos, etc. for better readability of the generated code
  return(
    drop_nulls(
      list(
        txt = opts$txt,
        pos = if (is.null(opts$pos) || opts$pos == "") NULL else opts$pos,
        cex = if (
          is.null(opts$cex) ||
            opts$cex == get_theme_value(theme, "title", "cex")
        ) {
          NULL
        } else {
          as.numeric(opts$cex)
        },
        tab = if (
          is.null(opts$tab) ||
            opts$tab == get_theme_value(theme, "title", "tab")
        ) {
          NULL
        } else {
          opts$tab
        },
        fg = opts$fg,
        inner = if (
          is.null(opts$inner) ||
            opts$inner == get_theme_value(theme, "title", "inner")
        ) {
          NULL
        } else {
          opts$inner
        },
        banner = if (
          is.null(opts$banner) ||
            opts$banner == get_theme_value(theme, "title", "banner")
        ) {
          NULL
        } else {
          opts$banner
        }
      )
    )
  )
}

prepare_credits_options <- function(opts) {
  # Replace value that are equal to defaults with NULL,
  # to avoid cluttering the generated code with default values
  # Cast to numeric to avoid having values like "2L" in the generated code
  mod_opts = utils::modifyList(
    opts,
    list(
      cex = if (opts$cex == arg_default(mapsf::mf_credits, "cex")) {
        NULL
      } else {
        as.numeric(opts$cex)
      }
    )
  )
  # Ensure arguments are in the order txt, pos, etc. for better readability of the generated code
  mod_opts <- c(
    list(txt = mod_opts$txt, pos = mod_opts$pos),
    mod_opts[setdiff(names(mod_opts), c("txt", "pos"))]
  )
  return(drop_nulls(mod_opts))
}

prepare_arrow_options <- function(opts) {
  # Replace value that are equal to defaults with NULL,
  # to avoid cluttering the generated code with default values
  # Cast to numeric to avoid having values like "2L" in the generated code
  mod_opts = utils::modifyList(
    opts,
    list(
      cex = if (opts$cex == arg_default(mapsf::mf_arrow, "cex")) {
        NULL
      } else {
        as.numeric(opts$cex)
      }
    )
  )
  return(prepare_map_element_options(mod_opts))
}

prepare_scale_options <- function(opts) {
  # Replace value that are equal to defaults with NULL,
  # to avoid cluttering the generated code with default values
  # Cast to numeric to avoid having values like "2L" in the generated code
  mod_opts = utils::modifyList(
    opts,
    list(
      cex = if (opts$cex == arg_default(mapsf::mf_scale, "cex")) {
        NULL
      } else {
        as.numeric(opts$cex)
      },
      lwd = if (opts$lwd == arg_default(mapsf::mf_scale, "lwd")) {
        NULL
      } else {
        as.numeric(opts$lwd)
      },
      scale_units = if (
        opts$scale_units == arg_default(mapsf::mf_scale, "scale_units")
      ) {
        NULL
      } else {
        opts$scale_units
      }
    )
  )
  return(prepare_map_element_options(mod_opts))
}

prepare_logo_options <- function(opts, for_script_display = T) {
  # Replace value that are equal to defaults with NULL,
  # to avoid cluttering the generated code with default values
  # Cast to numeric to avoid having values like "2L" in the generated code
  mod_opts = utils::modifyList(
    opts,
    list(
      cex = if (
        isTRUE(opts$resize) && opts$cex != arg_default(mapsf::mf_logo, "cex")
      ) {
        as.numeric(opts$cex)
      } else {
        NULL
      },
      resize = if (isTRUE(opts$resize)) NULL else opts$resize,
      filepath = NULL
    )
  )
  if (!for_script_display) {
    mod_opts$filename <- opts$filepath
  }
  # Also ensure filename is in the first place of the list for better readability of the generated code
  mod_opts <- c(
    list(filename = mod_opts$filename),
    mod_opts[setdiff(names(mod_opts), "filename")]
  )
  return(prepare_map_element_options(mod_opts))
}

prepare_text_options <- function(opts) {
  # Replace value that are equal to defaults with NULL,
  # to avoid cluttering the generated code with default values
  # Cast to numeric to avoid having values like "1L" in the generated code
  mod_opts = utils::modifyList(
    opts,
    list(
      cex = if (
        is.null(opts$cex) || opts$cex == arg_default(mapsf::mf_text, "cex")
      ) {
        NULL
      } else {
        as.numeric(opts$cex)
      },
      align = if (opts$align == arg_default(mapsf::mf_text, "align")) {
        NULL
      } else {
        opts$align
      },
      pos = if (opts$pos == arg_default(mapsf::mf_text, "pos")) {
        NULL
      } else {
        opts$pos
      },
      offset = if (opts$offset == arg_default(mapsf::mf_text, "offset")) {
        NULL
      } else {
        as.numeric(opts$offset)
      },
      line = if (opts$line == arg_default(mapsf::mf_text, "line")) {
        NULL
      } else {
        as.numeric(opts$line)
      },
      x = transform_string_vector(opts$x)
    )
  )
  # Ensure arguments are in the order x, txt, pos, etc. for better readability of the generated code
  # Also strip the "id" argument that is only used internally
  mod_opts <- c(
    list(x = mod_opts$x, txt = mod_opts$txt, pos = mod_opts$pos),
    mod_opts[setdiff(names(mod_opts), c("x", "txt", "pos", "id"))]
  )
  return(drop_nulls(mod_opts))
}

prepare_frame_options <- function(opts) {
  # Replace value that are equal to defaults with NULL,
  # to avoid cluttering the generated code with default values
  return(
    drop_nulls(
      list(
        extent = if (opts$extent == arg_default(mapsf::mf_frame, "extent")) {
          NULL
        } else {
          opts$extent
        },
        col = opts$col,
        lwd = if (opts$lwd == arg_default(mapsf::mf_frame, "lwd")) {
          NULL
        } else {
          opts$lwd
        },
        lty = if (opts$lty == arg_default(mapsf::mf_frame, "lty")) {
          NULL
        } else {
          opts$lty
        }
      )
    )
  )
}

#' Prepare map element options for code generation by transforming position strings
#' and dropping the "use" element.
#' @param opts A list of map element options
#' @return A cleaned list of options suitable for code generation
#' @noRd
prepare_map_element_options <- function(opts) {
  clean_opts = utils::modifyList(
    opts,
    list(pos = transform_string_vector(opts$pos), use = NULL)
  )
  return(drop_nulls(clean_opts))
}

#' Convert the state object into a list of steps for rendering
#' the map or generating the script
#' @param state A state object as a \code{shiny::reactiveValues}
#' @return A list of steps, where each step is a list with a "kind" element
#'   ("theme", "layer", or "element"), a "fun" element (the function name as a
#'   string) and an "args" element (a list of arguments for that function).
#'   Steps with context-dependent arguments (e.g., logo) may also have
#'   "args_run" and "args_script" fields; as such, backends should use
#'   \code{s$args_run \%||\% s$args} or \code{s$args_script \%||\% s$args}.
#' @noRd
state_to_steps <- function(state) {
  st <- state

  steps <- layers_to_steps(st$layers, st$export$x, st$export$expandBB)

  # Theme
  theme_args <- drop_nulls(st$theme)
  is_base_theme <- length(theme_args) == 1 && identical(theme_args$x, "base")

  steps <- c(
    list(list(
      kind = "theme",
      fun = "mf_theme",
      args = theme_args,
      skip_if = is_base_theme
    )),
    steps
  )

  # Title
  if (length(st$title) > 0 && nchar(st$title$txt %||% "") > 0) {
    steps <- c(
      steps,
      list(list(
        kind = "element",
        fun = "mf_title",
        args = prepare_title_options(st$title, st$theme$x)
      ))
    )
  }

  # Credits
  if (length(st$credits) > 0 && nchar(st$credits$txt %||% "") > 0) {
    steps <- c(
      steps,
      list(list(
        kind = "element",
        fun = "mf_credits",
        args = prepare_credits_options(st$credits)
      ))
    )
  }

  # Arrow
  me <- st$map_elements
  if (isTRUE(me$arrow$use) && me$arrow$pos != "interactive") {
    steps <- c(
      steps,
      list(list(
        kind = "element",
        fun = "mf_arrow",
        args = prepare_arrow_options(me$arrow)
      ))
    )
  }

  # Scale
  if (isTRUE(me$scale$use) && me$scale$pos != "interactive") {
    steps <- c(
      steps,
      list(list(
        kind = "element",
        fun = "mf_scale",
        args = prepare_scale_options(me$scale)
      ))
    )
  }

  # Logo - args_run and args_script differ (file path handling);
  # backends use s$args_run %||% s$args or s$args_script %||% s$args
  if (
    isTRUE(me$logo$use) &&
      !is.null(me$logo$filename) &&
      me$logo$pos != "interactive"
  ) {
    steps <- c(
      steps,
      list(list(
        kind = "element",
        fun = "mf_logo",
        args_run = prepare_logo_options(me$logo, for_script_display = FALSE),
        args_script = prepare_logo_options(me$logo, for_script_display = TRUE),
        comment = '# Note: replace by the complete file path of the logo on your computer'
      ))
    )
  }

  # Text annotations
  for (txt_item in st$texts) {
    if (nchar(txt_item$txt %||% "") > 0 && nchar(txt_item$x %||% "") > 0) {
      steps <- c(
        steps,
        list(list(
          kind = "element",
          fun = "mf_text",
          args = prepare_text_options(txt_item)
        ))
      )
    }
  }

  # Frame
  if (isTRUE(me$frame$use)) {
    steps <- c(
      steps,
      list(list(
        kind = "element",
        fun = "mf_frame",
        args = prepare_frame_options(me$frame)
      ))
    )
  }

  return(steps)
}

# #' Deparse an expression into a single string
# #' @param expr An R expression
# #' @return A character string
deparse11 <- function(expr) deparse1(expr, collapse = "\n", width.cutoff = 70L)

#' Build a call expression from function name and arguments
#' @param fun Function name as a string
#' @param args A named list of arguments
#' @return An R call expression
#' @noRd
build_call <- function(fun, args) {
  return(as.call(c(list(as.symbol(fun)), drop_nulls(args))))
}

#' Prepare the string that corresponds to an expression
#' from function name and arguments
#' @param fun Function name as a string
#' @param args A named list of arguments
#' @return A character string corresponding to the expression
#' @noRd
build_call_string <- function(fun, args) {
  return(deparse11(build_call(fun, args)))
}

#' Format R code using formatR for better readability in the generated script
#' @param lines A character vector of R code lines
#' @return A single character string with formatted R code
#' @noRd
format_code <- function(lines) {
  return(
    paste(
      formatR::tidy_source(
        text = lines,
        indent = 2,
        width.cutoff = 70,
        args.newline = TRUE,
        output = FALSE
      )$text.tidy,
      collapse = "\n"
    )
  )
}

#' Build R script from a state object
#' @param state A state object as a \code{shiny::reactiveValues}
#' @param include_libs Whether to include library calls
#' @param include_data_comment Whether to include a comment about the main data
#' @return A character string containing the R script
#' @noRd
build_script <- function(
  state,
  include_libs = TRUE,
  include_data_comment = TRUE
) {
  # Compute steps from state
  st <- state
  steps <- state_to_steps(st)

  theme_step <- Filter(function(s) s$kind == "theme", steps)[[1]]
  layer_steps <- Filter(function(s) s$kind == "layer", steps)
  element_steps <- Filter(function(s) s$kind == "element", steps)

  lines <- character(0)

  add_empty_line <- function() {
    lines <<- c(lines, "")
  }

  # Libraries
  if (isTRUE(include_libs)) {
    lines <- c(lines, "library(mapsf)")
    any_ext_data_used <- length(st$data_ext) > 0 &&
      any(vapply(
        layer_steps,
        function(s) {
          return(
            "x" %in%
              names(s$args) &&
              as.character(s$args$x) %in% names(st$data_ext)
          )
        },
        logical(1)
      ))
    if (any_ext_data_used) {
      lines <- c(lines, "library(sf)")
    }
    add_empty_line()
  }

  # Import data steps (for datasets loaded from files)
  if (length(st$data_ext) > 0) {
    for (data_name in names(st$data_ext)) {
      is_used <- any(vapply(
        layer_steps,
        function(s) {
          return(
            "x" %in%
              names(s$args) &&
              identical(as.character(s$args$x), data_name)
          )
        },
        logical(1)
      ))
      if (is_used) {
        data_path <- st$data_ext[[data_name]]$path
        com <- sprintf(
          '# Note: replace by the complete file path of "%s" on your computer',
          data_path
        )
        # Add the comment if it is not already present in the lines
        if (isTRUE(include_data_comment) && !any(grepl(com, lines, fixed = TRUE))) {
          lines <- c(lines, com)
        }

        # For GeoPackage files, we need to specify the layer name when reading the data
        if (grepl("\\.gpkg$", data_path, ignore.case = TRUE)) {
          lines <- c(
            lines,
            sprintf('%s <- st_read("%s", layer = "%s")', data_name, data_path, st$data_ext[[data_name]]$layer)
          )
        } else {
          lines <- c(
            lines,
            sprintf('%s <- st_read("%s")', data_name, data_path)
          )
        }
      }
    }
  }

  # Comment about data availability in the environment (after import data steps, otherwise,
  # of their is this comment + the comment about the import data step, formatR seems to merge
  # the two comments into one, which is not what we want)
  if (isTRUE(include_data_comment) && length(st$data_env) > 0) {
    # We need to check if each name in st$data_env is actually used in the steps
    used_data <- unique(
      unlist(
        lapply(layer_steps, function(s) {
          if ("x" %in% names(s$args)) {
            return(as.character(s$args$x))
          } else {
            return(NULL)
          }
        })
      )
    )
    relevant_data <- intersect(st$data_env, used_data)
    if (length(relevant_data) > 0) {
      lines <- c(
        lines,
        sprintf(
          "# Dataset%s assumed available: %s",
          if (length(relevant_data) > 1) "s" else "",
          paste(relevant_data, collapse = ", ")
        )
      )
    }
  }

  # Theme step
  if (!isTRUE(theme_step$skip_if)) {
    lines <- c(
      lines,
      build_call_string(theme_step$fun, theme_step$args)
    )
  }

  # Export settings
  exp_step <- clean_exp_step(st$export)
  lines <- c(
    lines,
    build_call_string(
      ifelse(st$export$device == "png", "mf_png", "mf_svg"),
      exp_step
    )
  )

  # Empty line before mapsf steps for readability (only if there is more than one step to display)
  if (length(steps) > 1) {
    add_empty_line()
  }

  # Layer steps
  for (s in layer_steps) {
    cs <- build_call_string(s$fun, drop_nulls(s$args))
    if (isTRUE(s$hidden)) {
      cs <- paste0("# ", cs)
    }
    lines <- c(lines, cs)
  }

  # Map element steps (title, credits, arrow, scale, logo, texts, frame)
  if (length(element_steps) > 0) {
    # Empty line before map elements for readability
    add_empty_line()
    for (s in element_steps) {
      if (!is.null(s$comment)) {
        lines <- c(lines, s$comment)
      }
      args <- drop_nulls(s$args_script %||% s$args)
      lines <- c(
        lines,
        build_call_string(s$fun, args)
      )
    }
  }

  # Empty line before finishing export
  add_empty_line()

  # Finish export
  lines <- c(lines, "dev.off()")

  # Clean up first named argument if it's "x", "txt" or "filename"
  lines <- gsub("\\(x = ", "(", lines)
  lines <- gsub("\\(txt = ", "(", lines)
  lines <- gsub("\\(filename = ", "(", lines)
  # Clean up first named argument if it's "pos" and the function is mf_arrow
  # (we cant do this for all functions because some functions have a "pos" argument that is not the first one
  # in the function signature but its the first one in the generated code, e.g., mf_scale)
  lines <- gsub("mf_arrow\\(pos = ", "mf_arrow(", lines)

  return(format_code(lines))
}

#' Take a state object and execute it
#' @param state A state object as a \code{shiny::reactiveValues}
#' @param env The environment in which to evaluate the calls
#' @return Invisible TRUE
#' @noRd
run_state <- function(state, env = attr(state, "settings")$mapsf_env) {
  do.call(require, list("mapsf", character.only = TRUE))

  # Compute steps from layers
  steps <- state_to_steps(state)

  # Call each step function with its arguments
  for (s in steps) {
    if (!isTRUE(s$skip_if) && !(isTRUE(s$hidden))) {
      args <- drop_nulls(s$args_run %||% s$args)
      do.call(match.fun(s$fun), args, envir = env)
    }
  }

  return(invisible(TRUE))
}

#' Load mapsf.gui HTML dependencies:
#' - base JS / CSS code
#' - theme swatch JS / CSS code
#' - portrayal swatch JS / CSS code
#' @return An \code{htmltools::htmlDependency} object
#' @noRd
html_dependency_mapsfgui <- function() {
  return(
    htmltools::htmlDependency(
      name = "mapsf.gui",
      version = utils::packageVersion("mapsf.gui"),
      package = "mapsf.gui",
      src = c(file = "assets/mapsf.gui"),
      script = c(
        "js/utils.js",
        "js/theme-swatch.js",
        "js/portrayal-swatch.js",
        "js/import-modal.js"
      ),
      stylesheet = c(
        "css/styles.css",
        "css/theme-swatch.css",
        "css/portrayal-swatch.css"
      ),
      all_files = TRUE
    )
  )
}

#' Load Highlight.js HTML dependency
#' @return An \code{htmltools::htmlDependency} object
#' @noRd
html_dependency_highlightjs <- function() {
  return(
    htmltools::htmlDependency(
      # Retrieved from https://cdn.jsdelivr.net/gh/highlightjs/cdn-release@11.9.0/build
      name = "highlightjs",
      version = "11.9.0",
      package = "mapsf.gui",
      src = c(file = "assets/highlightjs"),
      script = "highlight.min.js",
      stylesheet = "styles/gml.min.css"
    )
  )
}

mapsf_zoom_icon <- function(
  size = "1em",
  color = "currentColor",
  class = NULL,
  vertical_align = "-0.125em"
) {
  htmltools::tags$svg(
    xmlns = "http://www.w3.org/2000/svg",
    viewBox = "0 0 15 15",
    width = size,
    height = size,
    fill = color,
    class = class,
    style = paste0("vertical-align: ", vertical_align, "; flex-shrink: 0;"),
    htmltools::tags$path(
      `fill-rule` = "evenodd",
      d = "m 6.1946627,10.41229 c 0.069752,0.05718 0.1403371,0.112092 0.2131163,0.165546 L 6.592353,10.41229 Z M 5.5876617,9.451364 5.410699,9.6112012 4.52208,10.41229 0.57562219,13.970572 1.5042005,15 6.407779,10.577836 C 6.3349998,10.524382 6.2644147,10.46947 6.1946627,10.41229 6.080229,10.318475 5.9694696,10.220621 5.8635712,10.117353 c -0.012851,-0.01253 -0.023439,-0.02728 -0.036154,-0.03996 0.1173259,0.116804 0.2391633,0.229893 0.3672451,0.334897 H 6.592353 L 7.1670059,9.8947221 6.7674128,9.451364 Z M 10.557839,1.6117274 v 1.4385353 c 1.446413,0.486304 2.481283,1.8493513 2.481283,3.4650432 0,1.6165629 -1.03555,2.977904 -2.483186,3.4631405 -0.367198,0.1230816 -0.7620921,0.1902826 -1.1721396,0.1902826 -0.8195267,0 -1.5744712,-0.2663084 -2.1825396,-0.717365 H 6.7674128 L 7.1670059,9.8947221 6.592353,10.41229 6.407779,10.577836 c 0.835185,0.613422 1.8646262,0.978052 2.9760174,0.978052 2.7759756,0 5.0405816,-2.2646068 5.0405816,-5.0405821 0,-2.3722582 -1.653131,-4.3721061 -3.866539,-4.9035785 z M 9.3837964,1.4728213 c -2.7759745,0 -5.0424847,2.2665101 -5.0424847,5.0424846 0,1.0942743 0.3528771,2.1081463 0.9495094,2.9360581 h 0.2968406 l 0.6507659,-0.5860699 0.4642892,0.5137626 0.064696,0.072307 h 0.433844 C 6.3056312,8.7870016 5.7284707,7.7223894 5.7284707,6.5153059 c 0,-2.0266096 1.628716,-3.6553256 3.6553257,-3.6553256 0.071276,0 0.1428812,0.00173 0.2131163,0.00571 V 1.4766269 c -0.070409,-0.00294 -0.1420064,-0.00381 -0.2131163,-0.00381 z M 0.67456905,0.38630852 A 0.4808705,0.4808705 0 0 0 0.19315448,0.8677231 V 9.9327786 A 0.4808705,0.4808705 0 0 0 0.67456905,10.41229 H 4.52208 L 5.410699,9.6112012 C 5.3697251,9.5588107 5.3297441,9.505375 5.2908211,9.451364 H 1.1540808 V 1.3472348 h 8.4428319 v 0.1293921 c 0.3293282,0.013771 0.6505913,0.060585 0.9609263,0.1351005 V 0.8677231 A 0.4808705,0.4808705 0 0 0 10.076424,0.38630852 Z M 6.2384276,8.8652941 5.5876617,9.451364 H 6.7674128 Z M 9.5969127,1.4766269 v 1.3890618 c 0.3346832,0.018948 0.6568693,0.082346 0.9609263,0.184574 V 1.6117274 C 10.247504,1.5372115 9.9262409,1.4903977 9.5969127,1.4766269 Z M 5.2908211,9.451364 c 0.038923,0.054011 0.078904,0.1074467 0.1198779,0.1598372 L 5.5876617,9.451364 Z"
    )
  )
}

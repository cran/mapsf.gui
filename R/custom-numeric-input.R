#' Custom numeric input with required field validation
#' @param inputId The input id
#' @param label The input label
#' @param value The initial value
#' @param required_msg The message to show when the field is empty
#' @param ... Other arguments passed to \code{shiny::numericInput}
#' @return A shiny div tag containing the numeric input and validation message
#' @noRd
customNumericInput <- function(
  inputId,
  label,
  value,
  required_msg = "This field is required",
  ...
) {
  shiny::tags$div(
    shiny::numericInput(inputId, label, value, ...),
    shiny::tags$div(
      id = paste0(inputId, "_required_feedback"),
      class = "text-danger small",
      style = "display: none; margin-top: -10px; margin-bottom: 5px;",
      required_msg
    ),
    shiny::tags$script(shiny::HTML(sprintf(
      "(function() {
        function setup() {
          var el = document.getElementById('%s');
          if (!el) { setTimeout(setup, 100); return; }
          el.addEventListener('input', function() {
            var fb = document.getElementById('%s_required_feedback');
            fb.style.display = (this.value === '') ? 'block' : 'none';
          });
        }
        setup();
      })();",
      inputId,
      inputId
    ))),
    style = "width: 100%;"
  )
}

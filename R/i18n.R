#' Update the current language (in shiny.i18n)
#' and set the active state of the language switcher buttons
#' @param lang The language code to switch to
#' @param session The Shiny session object
#' @noRd
update_current_lang <- function(lang, session) {
  shinyjs::runjs(sprintf(
    "
    document.querySelectorAll('.lang-switcher .btn').forEach(function(btn) {
      btn.classList.toggle('active', btn.dataset.lang === '%s');
    });
  ",
    lang
  ))
  shiny.i18n::update_lang(lang, session)
}

#' Choose an appropriate lang by using the language given in the
#' query string parameter or by detecting the browser language
#'
#' @param session Shiny session object
#' @param supported_langs A vector of supported language codes
#' @return A language code to use for the session
#' @noRd
detect_lang <- function(session, supported_langs) {
  # Start by checking if there's a "lang" parameter in the query string
  #  and if it's supported
  query <- shiny::isolate({
    shiny::parseQueryString(session$clientData$url_search)
  })
  if (!is.null(query$lang) && query$lang %in% supported_langs) {
    return(query$lang)
  }

  # Get stuff like "fr-FR,fr;q=0.9,en-US;q=0.8,en;q=0.7"
  # or sometimes just "fr"
  accept_lang <- session$request$HTTP_ACCEPT_LANGUAGE
  # Match the first two letters against the supported languages
  # and return the first match
  if (!is.null(accept_lang)) {
    lang <- substr(accept_lang, 1, 2)
    if (lang %in% supported_langs) {
      return(lang)
    }
  }

  # Otherwise, default to english
  return("en")
}

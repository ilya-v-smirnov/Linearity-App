# Entry point run_app(), UI cached per language, language from the browser, validation wrapper, notes box.

#' Run the Linearity App
#'
#' @param lang Default interface language (see [supported_languages()]). It can
#'   be changed in the app or with the URL parameter `?lang=ru`.
#' @param ... Options passed to [shiny::shinyApp()], e.g. `port` or `launch.browser`.
#'
#' @return A shiny app object.
#' @export
#' @examples
#' if (interactive()) {
#'     run_app(lang = 'ru')
#' }
run_app <- function(lang = 'en', ...) {
    lang <- match_lang(lang)
    shiny::shinyApp(
        ui = cached_ui(default_lang = lang),
        server = function(input, output, session) app_server(input, output, session, default_lang = lang),
        options = list(...)
    )
}


#' User Interface Built Once per Language
#'
#' The page depends on the request only through its language, and building it
#' takes a noticeable time. The interface is built at the first request in a
#' language and reused for the next ones, so that opening the page, and
#' repeated requests such as health checks, do not keep R busy.
#'
#' @param default_lang Language used when the URL has no `lang` parameter.
#'
#' @return A function of the request that returns the shiny UI.
#' @keywords internal
cached_ui <- function(default_lang = 'en') {
    cache <- new.env(parent = emptyenv())
    function(request) {
        lang <- request_lang(request, default_lang)
        page <- cache[[lang]]
        if (is.null(page)) {
            page <- app_ui(request, default_lang = default_lang)
            assign(lang, page, envir = cache)
        }
        page
    }
}


#' Language Requested by the Browser
#'
#' @param request A shiny request (`session$request` or the request passed to the UI).
#' @param default Default language.
#'
#' @return A supported language code.
#' @keywords internal
request_lang <- function(request, default = 'en') {
    query <- shiny::parseQueryString(if (is.null(request$QUERY_STRING)) '' else request$QUERY_STRING)
    match_lang(if (is.null(query$lang)) default else query$lang)
}


#' Run an Expression and Show Errors as Validation Messages
#'
#' Errors are shown as grey text in the outputs instead of red error messages.
#'
#' @param expr Expression to evaluate.
#' @param key Dictionary key of the message template (with a `{message}` placeholder).
#' @param lang Language code.
#'
#' @return Value of `expr`.
#' @keywords internal
with_validation <- function(expr, key, lang) {
    tryCatch(expr, error = function(e) {
        if (inherits(e, c('shiny.silent.error', 'validation'))) stop(e)
        shiny::validate(shiny::need(FALSE, tr(key, lang, message = condition_text(e, lang))))
    })
}


#' Warnings Box
#'
#' @param notes Character vector of warnings.
#' @param lang Language code.
#'
#' @return A shiny tag or `NULL`.
#' @keywords internal
notes_ui <- function(notes, lang) {
    if (length(notes) == 0) return(NULL)
    shiny::div(class = 'alert alert-warning',
               shiny::strong(tr('common.warnings', lang)),
               shiny::tags$ul(lapply(notes, shiny::tags$li)))
}

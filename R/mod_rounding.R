# Rounding module: rounding function and precision of the values shown (not of the calculation).

#' Rounding Module
#'
#' @param id Module id.
#' @param lang Language code.
#' @param analysis Reactive with the imported analysis (see [analysis_file]),
#'   `NULL` for none: its rounding is restored.
#'
#' @return `mod_rounding_server()` returns a reactive list with `fun`
#'   (rounding function), `par` (its parameter) and `name` (`"signif"` or
#'   `"round"`).
#' @name mod_rounding
#' @keywords internal
NULL

#' @rdname mod_rounding
mod_rounding_ui <- function(id, lang) {
    ns <- shiny::NS(id)
    t <- function(key) tr(key, lang)
    # Reads as a sentence: "Round concentrations to [3] (o) significant figures ( ) decimal places"
    shiny::tagList(
        shiny::numericInput(ns('par'), t('rounding.to'), value = 3, step = 1, min = 1, max = 7, width = '100%'),
        shiny::radioButtons(ns('fun'), NULL,
                            choices = stats::setNames(c('signif', 'round'),
                                                      c(t('rounding.signif'), t('rounding.round'))),
                            selected = 'signif')
    )
}

#' @rdname mod_rounding
mod_rounding_server <- function(id, analysis = shiny::reactive(NULL)) {
    shiny::moduleServer(id, function(input, output, session) {
        # The digits of an imported analysis, kept from the default that follows the change of the function
        restored <- NULL
        shiny::observeEvent(analysis(), {
            r <- analysis()$rounding
            if (!identical(r$fun, input$fun)) restored <<- r$par
            shiny::updateRadioButtons(session, 'fun', selected = r$fun)
            shiny::updateNumericInput(session, 'par', value = r$par, min = if (r$fun == 'round') -7 else 1, max = 7)
        })
        shiny::observeEvent(input$fun, ignoreInit = TRUE, {
            par <- restored
            restored <<- NULL
            if (input$fun == 'round') {
                shiny::updateNumericInput(session, 'par', value = or(par, 2), min = -7, max = 7)
            } else {
                shiny::updateNumericInput(session, 'par', value = or(par, 3), min = 1, max = 7)
            }
        })

        shiny::reactive({
            shiny::req(input$fun, input$par)
            list(fun = switch(input$fun, 'round' = round, signif), par = input$par, name = input$fun)
        })
    })
}

# Application server: wires the step modules together (template -> criteria -> import -> curve ->
# summary/results -> report). Start here to see which reactive flows into which module.

#' Application Server
#'
#' @param input,output,session Shiny server arguments.
#' @param default_lang Language used when the URL has no `lang` parameter.
#'
#' @return Called for its side effects.
#' @keywords internal
app_server <- function(input, output, session, default_lang = 'en') {
    # The websocket request has no query string: read it from the client data
    search <- shiny::isolate(session$clientData$url_search)
    lang <- request_lang(list(QUERY_STRING = search), default_lang)

    # The analysis imported on the Data import step (NULL for a data file): every module restores its settings
    analysis <- shiny::reactiveVal(NULL)

    template <- mod_template_server('template', lang, analysis, show_import = function() {
        bslib::nav_select('tabs', 'data', session = session)
    })
    # The type of analysis sets the acceptance criteria; no data are loaded before it is chosen
    criteria <- mod_criteria_server('criteria', lang, analysis)
    import <- mod_import_server('import', lang, by = template$by, type = criteria$type, analysis = analysis,
                                filled = template$filled)
    rounding <- mod_rounding_server('rounding', analysis)
    options <- mod_quant_options_server('results-options', lang, analysis)
    curve <- mod_curve_server('curve', lang, import$data, rounding, criteria$criteria, options, import$analyte,
                              analysis)
    summary <- mod_summary_server('summary', lang, curve, rounding, analysis)
    results <- mod_results_server('results', lang, curve, by = template$by, rounding = rounding, analysis = analysis)
    # The settings of the steps for the analysis file
    state <- list(import$state, criteria$state, curve$state, results$state, summary$state,
                  function() {
                      list(view = list(by = template$by()), options = options()$inputs,
                           rounding = list(fun = rounding()$name, par = rounding()$par))
                  })
    mod_report_server('report', lang, curve, summary, rounding, criteria$type,
                      sheets = list(import$sheets, curve$sheets, results$sheets, summary$sheets),
                      analysis = analysis, state = state)
}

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

    template <- mod_template_server('template', lang)
    # The type of analysis sets the acceptance criteria; no data are loaded before it is chosen
    criteria <- mod_criteria_server('criteria', lang)
    import <- mod_import_server('import', lang, by = template$by, type = criteria$type)
    rounding <- mod_rounding_server('rounding')
    options <- mod_quant_options_server('results-options', lang)
    curve <- mod_curve_server('curve', lang, import$data, rounding, criteria$criteria, options, import$analyte)
    summary <- mod_summary_server('summary', lang, curve, rounding)
    results <- mod_results_server('results', lang, curve, by = template$by, rounding = rounding)
    mod_report_server('report', lang, curve, summary, rounding, criteria$type,
                      sheets = list(import$sheets, curve$sheets, results$sheets, summary$sheets))
}

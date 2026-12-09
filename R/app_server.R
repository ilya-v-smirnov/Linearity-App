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
    data <- mod_import_server('import', lang, by = template$by, type = criteria$type)$data
    rounding <- mod_rounding_server('rounding')
    options <- mod_quant_options_server('results-options', lang)
    curve <- mod_curve_server('curve', lang, data, rounding, criteria$criteria, options)
    summary <- mod_summary_server('summary', lang, curve, rounding)
    mod_results_server('results', lang, curve, by = template$by, rounding = rounding)
    mod_report_server('report', lang, curve, summary, rounding, criteria$type)
}

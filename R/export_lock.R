# Export lock shared by every step: units of the calibrator, export buttons that stay locked until the
# units, a usable background and the analyte are given, and the dialogs explaining why.
# Key: unit_choices(), units_chosen(), export_button_ui(), export_lock(), observe_locked_export().
# Used by mod_curve.R, mod_import.R, mod_results.R, mod_summary.R, mod_report.R.

#' X-axis Unit Choices
#' @keywords internal
unit_choices <- function(lang) {
    stats::setNames(
        c('', ', pg/ml', ', ng/ml', ', \u03bcg/ml', ', mg/ml', ', ng/\u03bcl', ', nM', ', \u03bcM', ', mM'),
        c(tr('curve.unit_none', lang), 'pg/ml', 'ng/ml', 'ug/ml', 'mg/ml', 'ng/ul', 'nM', 'uM', 'mM')
    )
}


#' Are the Units of the Calibrator Chosen?
#'
#' @param units Value of the units input (see [unit_choices()]); `""` is
#'   "None".
#'
#' @return `TRUE` or `FALSE`.
#' @keywords internal
units_chosen <- function(units) length(units) == 1 && !is.na(units) && nzchar(units)


#' Export Button That Requires the Units of the Calibrator
#'
#' Figures, tables and reports are exported only after the units of the
#' calibrator concentrations are chosen on the standard curve step. Until
#' then the button looks the same but is an action button with the id
#' `<id>_locked`: a click shows a message asking for the units (see
#' [observe_locked_export()]) instead of downloading.
#'
#' @param id Namespaced id of the download output.
#' @param label Label of the button.
#' @param icon Name of the icon.
#' @param ready Whether the units are chosen (see [units_chosen()]).
#'
#' @param class Bootstrap class of the colour of the button (as `btn-danger`
#'   for a PDF file, `btn-success` for an Excel workbook).
#'
#' @return A download button or an action button.
#' @keywords internal
export_button_ui <- function(id, label, icon, ready, class = 'btn-primary') {
    if (isTRUE(ready)) {
        return(shiny::downloadButton(id, label, icon = shiny::icon(icon), class = paste(class, 'w-100')))
    }
    shiny::actionButton(paste0(id, '_locked'), label, icon = shiny::icon(icon),
                        class = paste(class, 'w-100 export-locked'))
}


#' Message Asking for the Units of the Calibrator
#'
#' @param lang Language code.
#' @return A modal dialog.
#' @keywords internal
units_modal <- function(lang = 'en') {
    shiny::modalDialog(
        title = shiny::span(shiny::icon('triangle-exclamation', class = 'text-warning'), ' ',
                            tr('export.units_title', lang)),
        tr('export.units_needed', lang),
        footer = shiny::modalButton(tr('export.ok', lang)),
        easyClose = TRUE
    )
}


#' Message Saying That the Background Is Unavailable
#'
#' @param lang Language code.
#' @return A modal dialog.
#' @keywords internal
background_modal <- function(lang = 'en') {
    shiny::modalDialog(
        title = shiny::span(shiny::icon('triangle-exclamation', class = 'text-danger'), ' ',
                            tr('quality.background_unavailable', lang)),
        tr('export.background_needed', lang),
        footer = shiny::modalButton(tr('export.ok', lang)),
        easyClose = TRUE
    )
}


#' Message Asking for the Analyte
#'
#' @param lang Language code.
#' @return A modal dialog.
#' @keywords internal
analyte_modal <- function(lang = 'en') {
    shiny::modalDialog(
        title = shiny::span(shiny::icon('triangle-exclamation', class = 'text-warning'), ' ',
                            tr('export.analyte_title', lang)),
        tr('export.analyte_needed', lang),
        footer = shiny::modalButton(tr('export.ok', lang)),
        easyClose = TRUE
    )
}


#' Why Exports Are Locked
#'
#' @param units_ok Whether the units of the calibrator are chosen (see
#'   [units_chosen()]).
#' @param background Status of the background (see [background_summary()]),
#'   or `NULL` when it is not known.
#' @param analyte_ok Whether the analyte is given on the Data import step.
#'
#' @return `NULL` when the exports are ready, otherwise `"analyte"`, `"units"`
#'   or `"background"`, in the order of the steps.
#' @keywords internal
export_lock <- function(units_ok, background = NULL, analyte_ok = TRUE) {
    if (!isTRUE(analyte_ok)) return('analyte')
    if (!isTRUE(units_ok)) return('units')
    if (identical(background, 'unavailable')) return('background')
    NULL
}


#' Message on a Click of a Locked Export Button
#'
#' Shows [analyte_modal()], [units_modal()] or [background_modal()] when the
#' action button of [export_button_ui()] is clicked, i.e. when the analyte is
#' not given, the units of the calibrator are not chosen or the background is
#' unavailable.
#'
#' @param input Input of the module.
#' @param id Id of the download output within the module.
#' @param lang Language code.
#' @param lock Function returning the reason of the lock (see
#'   [export_lock()]).
#'
#' @return Called for its side effect.
#' @keywords internal
observe_locked_export <- function(input, id, lang = 'en', lock = function() 'units') {
    force(id)
    shiny::observeEvent(input[[paste0(id, '_locked')]], {
        shiny::showModal(switch(lock(), analyte = analyte_modal(lang), background = background_modal(lang),
                                units_modal(lang)))
    })
}

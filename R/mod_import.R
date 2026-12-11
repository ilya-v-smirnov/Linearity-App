# Data import step (Shiny module): analysis type and file input, validation, imported table, analyte.
# Key: mod_import_ui(), mod_import_server() -> data, analyte, sheets; export_filename(), clean_analyte().

#' Data Import Step Module
#'
#' Step 2 of the analysis: the type of analysis and the file input (sidebar)
#' and the view of the imported data: summary, problems found in the file,
#' plate map and table. The type of analysis sets the acceptance criteria (see
#' [mod_criteria]): the file input is shown once a type is chosen, and the
#' custom criteria are edited in a tab of their own, next to the data. Plate
#' workbooks and tables are recognised automatically (see [read_assay()]).
#'
#' @param id Module id.
#' @param lang Language code.
#' @param criteria_id Id of the module of the acceptance criteria.
#' @param by Reactive with the filling direction of the plate (`"column"` or
#'   `"row"`): the order of the rows of the table.
#' @param type Reactive with the code of the type of analysis (see
#'   [analysis_types()]); while it is `"none"` no data are passed on. `NULL`:
#'   the data are passed on without a type.
#'
#' The analyte (the substance determined) is required: the file input is
#' shown only once it is given. Cleared after the file is loaded, the data are
#' kept and the exports are locked until it is given again (see
#' [export_lock()]).
#'
#' @return `mod_import_server()` returns a list of reactives: `data` (the
#'   validated data), `file` (the uploaded file), `analyte` (the analyte,
#'   trimmed; `""` when not given) and `sheets` (the imported table and the
#'   problems found in the file, for the workbook of all tables, see
#'   [table_sheet()]).
#' @name mod_import
#' @keywords internal
NULL

#' @rdname mod_import
mod_import_ui <- function(id, lang, criteria_id = 'criteria') {
    ns <- shiny::NS(id)
    bslib::layout_sidebar(
        sidebar = step_sidebar(mod_import_input_ui(id, lang, criteria_id)),
        bslib::navset_card_underline(
            id = ns('tabs'),
            full_screen = TRUE,
            bslib::nav_panel(tr('data.imported', lang), value = 'data', icon = shiny::icon('table'),
                             mod_import_table_ui(id, lang)),
            # Shown for the custom type only (by the server)
            bslib::nav_panel(tr('crit.title', lang), value = 'criteria', icon = shiny::icon('sliders'),
                             mod_criteria_edit_ui(criteria_id, lang))
        )
    )
}

#' @rdname mod_import
mod_import_input_ui <- function(id, lang, criteria_id = 'criteria') {
    ns <- shiny::NS(id)
    # The file is loaded once the type of analysis (the acceptance criteria) is chosen and the analyte given
    chosen <- sprintf("input['%s'] != 'none'", shiny::NS(criteria_id, 'type'))
    named <- sprintf("(input['%s'] || '').trim() != ''", ns('analyte'))
    shiny::tagList(
        mod_criteria_type_ui(criteria_id, lang),
        sidebar_group(
            with_tooltip(tr('import.analyte', lang), tr('import.analyte_help', lang)), 'vial',
            shiny::textInput(ns('analyte'), NULL, placeholder = tr('import.analyte_placeholder', lang),
                             width = '100%')
        ),
        shiny::conditionalPanel(
            sprintf('%s && %s', chosen, named),
            shiny::fileInput(ns('file'), label = tr('import.choose', lang), accept = c('.csv', '.xlsx')),
            shiny::helpText(tr('import.help', lang))
        ),
        shiny::conditionalPanel(sprintf('!(%s)', chosen), shiny::helpText(tr('import.type_first', lang))),
        shiny::conditionalPanel(sprintf('(%s) && !(%s)', chosen, named),
                                shiny::helpText(tr('import.analyte_first', lang)))
    )
}

#' @rdname mod_import
mod_import_table_ui <- function(id, lang = 'en') {
    ns <- shiny::NS(id)
    shiny::div(
        class = 'step-view',
        shiny::uiOutput(ns('empty')),
        shiny::uiOutput(ns('summary')),
        shiny::uiOutput(ns('problems')),
        shiny::uiOutput(ns('plate_fill_ui')),
        shiny::uiOutput(ns('plate')),
        shiny::uiOutput(ns('table_title')),
        shiny::tableOutput(ns('table'))
    )
}

#' @rdname mod_import
mod_import_server <- function(id, lang, by = shiny::reactive('column'), type = NULL) {
    shiny::moduleServer(id, function(input, output, session) {
        ns <- session$ns
        t <- function(key) tr(key, lang)

        analyte <- shiny::reactive(clean_analyte(input$analyte))

        # No type of analysis, no data: the file is kept for when a type is chosen again
        chosen <- shiny::reactive(is.null(type) || !identical(type(), 'none'))

        # The editor of the custom criteria opens when the type is chosen
        if (!is.null(type)) {
            shiny::observeEvent(type(), {
                if (identical(type(), 'custom')) {
                    bslib::nav_show('tabs', 'criteria', select = TRUE)
                } else {
                    bslib::nav_select('tabs', 'data')
                    bslib::nav_hide('tabs', 'criteria')
                }
            })
        }

        imported <- shiny::reactive({
            file <- input$file
            shiny::req(file, chosen())
            tryCatch({
                data <- check_assay(read_assay(file$datapath))
                list(data = data, problems = attr(data, 'problems'), error = NULL)
            }, error = function(e) {
                list(data = NULL, problems = e$problems, error = e)
            })
        })

        data <- shiny::reactive({
            x <- imported()
            if (!is.null(x$error)) {
                shiny::validate(shiny::need(FALSE, tr('common.import_error', lang,
                                                      message = condition_text(x$error, lang))))
            }
            x$data
        })

        # Without the error message: it is shown once, in the summary
        valid <- shiny::reactive({
            shiny::req(is.null(imported()$error))
            imported()$data
        })

        problems <- shiny::reactive(problems_table(imported()$problems, lang))

        output$empty <- shiny::renderUI({
            if (!chosen()) {
                return(shiny::div(class = 'empty-state',
                                  shiny::icon('flask', class = 'fa-2x'),
                                  shiny::p(t('data.no_type'))))
            }
            if (!is.null(input$file)) return(NULL)
            if (!nzchar(analyte())) {
                return(shiny::div(class = 'empty-state',
                                  shiny::icon('vial', class = 'fa-2x'),
                                  shiny::p(t('data.no_analyte'))))
            }
            shiny::div(class = 'empty-state',
                       shiny::icon('file-arrow-up', class = 'fa-2x'),
                       shiny::p(t('data.no_file')))
        })

        output$summary <- shiny::renderUI({
            d <- data()
            shiny::tagList(
                shiny::p(class = 'text-muted', shiny::icon('file'), ' ', input$file$name),
                data_summary_ui(data_counts(d), 'well' %in% names(d), lang)
            )
        })

        output$problems <- shiny::renderUI({
            if (is.null(problems())) return(NULL)
            shiny::div(class = 'alert alert-warning',
                       shiny::strong(t('import.problems')),
                       shiny::tableOutput(ns('problems_table')))
        })
        output$problems_table <- shiny::renderTable(problems())

        # The title of the plate map and the choice of its fill: rebuilt with the data only, keeping the
        # fill chosen while the new data allow it
        output$plate_fill_ui <- shiny::renderUI({
            d <- valid()
            if (!'well' %in% names(d) || all(is.na(d$well))) return(NULL)
            modes <- plate_fill_modes(d, lang)
            chosen <- shiny::isolate(input$plate_fill)
            shiny::tagList(
                shiny::h5(t('data.plate_map')),
                shiny::div(class = 'fill-toggles',
                           shiny::radioButtons(ns('plate_fill'), with_tooltip(t('data.fill'), t('data.fill_help')),
                                               choices = modes, inline = TRUE,
                                               selected = if (!is.null(chosen) && chosen %in% modes) chosen))
            )
        })

        output$plate <- shiny::renderUI({
            d <- valid()
            mode <- input$plate_fill
            if (is.null(mode) || !mode %in% plate_fill_modes(d, lang)) mode <- 'type'
            grids <- data_plate_grids(d, plate_fill(d, mode, lang))
            if (is.null(grids)) return(NULL)
            plate_map(grids$codes, grids$values, grids$types, lang,
                      colours = grids$colours, keys = grids$keys, legend = grids$legend)
        })

        output$table_title <- shiny::renderUI({
            shiny::req(valid())
            shiny::h5(class = 'import-table-title', t('data.table'))
        })

        shown <- shiny::reactive({
            out <- valid()
            attr(out, 'problems') <- NULL
            if ('well' %in% names(out)) out <- out[well_order(out$well, by()), , drop = FALSE]
            out
        })
        # The concentrations and the dilutions without trailing zeros (1000, 2, 0.0625), the OD with four
        # decimals; the numbers stay right-aligned
        output$table <- shiny::renderTable({
            out <- shown()
            for (col in intersect(c('conc', 'dilution'), names(out))) {
                if (is.numeric(out[[col]])) out[[col]] <- plain_numbers(out[[col]])
            }
            out
        }, digits = 4, na = '', align = function() {
            paste(ifelse(vapply(shown(), is.numeric, logical(1)), 'r', 'l'), collapse = '')
        })

        sheets <- shiny::reactive({
            safe <- function(x) tryCatch(x, error = function(e) NULL)
            list(table_sheet(t('data.imported'), safe(shown())), table_sheet(t('import.problems'), safe(problems())))
        })

        list(data = data, file = shiny::reactive(input$file), analyte = analyte, sheets = sheets)
    })
}


#' Numbers Without Trailing Zeros
#'
#' For the table of the imported data: `1000`, `2`, `0.0625` in place of
#' `1000.0000`, `2.0000`, `0.0625`; six significant digits at most.
#'
#' @param x Numeric vector.
#'
#' @return A character vector, `NA` where `x` is `NA`.
#' @keywords internal
plain_numbers <- function(x) {
    vapply(x, function(v) {
        if (is.na(v)) NA_character_ else format(v, digits = 6, scientific = FALSE, drop0trailing = TRUE, trim = TRUE)
    }, '', USE.NAMES = FALSE)
}


#' The Analyte as Given by the User
#'
#' @param x Text of the input.
#'
#' @return The text without surrounding spaces; `""` for none.
#' @keywords internal
clean_analyte <- function(x) {
    if (length(x) != 1 || is.na(x)) return('')
    trimws(x)
}


#' Name of an Exported File
#'
#' The date, the analyte and the content, joined by `_`; the characters that
#' a file name cannot hold are replaced by `-` and the spaces by `_`.
#'
#' @param date Date of the file.
#' @param analyte The analyte, or `""` for none.
#' @param what The content, e.g. `"report_short"`.
#' @param ext Extension, without the dot.
#'
#' @return A file name.
#' @keywords internal
export_filename <- function(date, analyte, what, ext) {
    analyte <- gsub('[\\\\/:*?"<>|[:cntrl:]]', '-', clean_analyte(analyte))
    analyte <- gsub('\\s+', '_', analyte)
    parts <- c(as.character(date), if (nzchar(analyte)) analyte, what)
    paste0(paste(parts, collapse = '_'), '.', ext)
}


#' The Analyte Passed On by the Standard Curve Module
#'
#' @param curve List of reactives returned by [mod_curve_server()].
#'
#' @return The analyte; `""` when not given.
#' @keywords internal
analyte_of <- function(curve) {
    if (is.null(curve$analyte)) return('')
    clean_analyte(curve$analyte())
}

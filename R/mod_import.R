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
#' @return `mod_import_server()` returns a list of reactives: `data` (the
#'   validated data) and `file` (the uploaded file).
#' @name mod_import
#' @keywords internal
NULL

#' @rdname mod_import
mod_import_ui <- function(id, lang, criteria_id = 'criteria') {
    ns <- shiny::NS(id)
    bslib::layout_sidebar(
        sidebar = bslib::sidebar(width = 320, mod_import_input_ui(id, lang, criteria_id)),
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
    # The file is loaded once the type of analysis (the acceptance criteria) is chosen
    chosen <- sprintf("input['%s'] != 'none'", shiny::NS(criteria_id, 'type'))
    shiny::tagList(
        mod_criteria_type_ui(criteria_id, lang),
        shiny::conditionalPanel(
            chosen,
            shiny::fileInput(ns('file'), label = tr('import.choose', lang), accept = c('.csv', '.xlsx')),
            shiny::helpText(tr('import.help', lang))
        ),
        shiny::conditionalPanel(sprintf('!(%s)', chosen), shiny::helpText(tr('import.type_first', lang)))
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
            shiny::div(class = 'empty-state',
                       shiny::icon('file-arrow-up', class = 'fa-2x'),
                       shiny::p(t('data.no_file')))
        })

        output$summary <- shiny::renderUI({
            d <- data()
            shiny::tagList(
                shiny::p(class = 'text-muted', shiny::icon('file'), ' ', input$file$name),
                data_summary_ui(data_counts(d), 'well' %in% names(d), lang),
                background_import_ui(d, lang)
            )
        })

        output$problems <- shiny::renderUI({
            if (is.null(problems())) return(NULL)
            shiny::div(class = 'alert alert-warning',
                       shiny::strong(t('import.problems')),
                       shiny::tableOutput(ns('problems_table')))
        })
        output$problems_table <- shiny::renderTable(problems())

        output$plate <- shiny::renderUI({
            grids <- data_plate_grids(valid())
            if (is.null(grids)) return(NULL)
            shiny::tagList(shiny::h5(t('data.plate_map')),
                           plate_map(grids$codes, grids$values, grids$types, lang))
        })

        output$table_title <- shiny::renderUI({
            shiny::req(valid())
            shiny::h5(t('data.table'))
        })

        output$table <- shiny::renderTable({
            out <- valid()
            attr(out, 'problems') <- NULL
            if ('well' %in% names(out)) out <- out[well_order(out$well, by()), , drop = FALSE]
            out
        }, digits = 4, na = '')

        list(data = data, file = shiny::reactive(input$file))
    })
}

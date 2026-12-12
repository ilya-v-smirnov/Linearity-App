# Data import step (Shiny module): analysis type and file input, validation, imported table, analyte;
# import of a saved analysis and of the examples (analysis_file.R), with its comments.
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
#' A saved analysis (see [analysis_file]) or an example (see
#' [demo_analyses()]) is loaded from the panel under the data file; it needs no
#' type and no analyte. Set in `analysis`, it is restored by every module, each its own
#' settings; a run already loaded is replaced after a confirmation. The sub-tab
#' of the comments is shown while an imported analysis is loaded and holds the
#' same text as that of the Report step (see [comments_ui()]). A new data file
#' ends the imported analysis (`analysis` becomes `NULL`).
#'
#' The plate filled in on the Template step is data like those of a file: it
#' replaces a run already loaded after a confirmation and ends the imported
#' analysis; a data file loaded afterwards takes its place.
#'
#' @param analysis [shiny::reactiveVal()] with the imported analysis, shared
#'   by the modules; `NULL` for none.
#' @param filled Reactive with the plate passed from the Template step, a list
#'   of `id`, `data` and `time` (see [mod_template]); `NULL` for none.
#'
#' @return `mod_import_server()` returns a list of reactives: `data` (the
#'   validated data), `file` (the uploaded file), `analyte` (the analyte,
#'   trimmed; `""` when not given), `sheets` (the imported table and the
#'   problems found in the file, for the workbook of all tables, see
#'   [table_sheet()]) and `state` (the source file, the data and the analyte
#'   for the analysis file; `NULL` without data).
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
                             mod_criteria_edit_ui(criteria_id, lang)),
            # Shown for an imported analysis only (by the server)
            bslib::nav_panel(tr('analysis.comments', lang), value = 'comments', icon = shiny::icon('comment'),
                             comments_ui(ns('comments'), lang))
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
                                shiny::helpText(tr('import.analyte_first', lang))),
        sidebar_group(
            with_tooltip(tr('analysis.group', lang), tr('analysis.import_help', lang)), 'box-open',
            # The button of the file input alone: the name of the file is shown with the data
            shiny::div(class = 'analysis-upload',
                       shiny::fileInput(ns('analysis_file'), NULL, accept = '.json', width = '100%',
                                        buttonLabel = shiny::tagList(shiny::icon('folder-open'),
                                                                     tr('analysis.import', lang)))),
            demo_menu_ui(ns, lang)
        )
    )
}

#' @rdname mod_import
mod_import_table_ui <- function(id, lang = 'en') {
    ns <- shiny::NS(id)
    shiny::div(
        class = 'step-view',
        shiny::uiOutput(ns('empty')),
        shiny::uiOutput(ns('summary')),
        shiny::uiOutput(ns('differences')),
        shiny::uiOutput(ns('problems')),
        shiny::uiOutput(ns('plate_fill_ui')),
        shiny::uiOutput(ns('plate')),
        shiny::uiOutput(ns('table_title')),
        shiny::tableOutput(ns('table'))
    )
}

#' @rdname mod_import
mod_import_server <- function(id, lang, by = shiny::reactive('column'), type = NULL,
                              analysis = shiny::reactiveVal(NULL), filled = NULL) {
    shiny::moduleServer(id, function(input, output, session) {
        ns <- session$ns
        t <- function(key) tr(key, lang)

        analyte <- shiny::reactive(clean_analyte(input$analyte))

        # No type of analysis, no data: the file is kept for when a type is chosen again
        # A value of its own, so that another type does not load the data again (and reset the curve)
        chosen <- shiny::reactiveVal(is.null(type))

        # The editor of the custom criteria opens when the type is chosen (not when it comes with an analysis)
        typed <- NULL
        if (!is.null(type)) {
            shiny::observeEvent(type(), {
                chosen(!identical(type(), 'none'))
                saved <- analysis()
                restored <- !is.null(saved) && !identical(typed, saved$id) && identical(type(), saved$type)
                if (restored) typed <<- saved$id
                if (identical(type(), 'custom')) {
                    bslib::nav_show('tabs', 'criteria', select = !restored)
                } else {
                    if (identical(input$tabs, 'criteria')) bslib::nav_select('tabs', 'data')
                    bslib::nav_hide('tabs', 'criteria')
                }
            })
        }

        # Import of an analysis ------------------------------------------------
        # A run loaded is replaced after a confirmation; a file that cannot be read changes nothing
        waiting <- NULL
        imports <- 0
        open_analysis <- function(path, name) {
            saved <- tryCatch(read_analysis(path, lang), error = identity)
            if (inherits(saved, 'error')) {
                # An error that is not one of the checks: the file has another structure
                text <- if (inherits(saved, 'lin_error')) condition_text(saved, lang) else t('analysis.error_format')
                return(shiny::showModal(shiny::modalDialog(
                    title = t('analysis.error_title'),
                    text,
                    footer = shiny::modalButton(t('export.ok')), easyClose = TRUE
                )))
            }
            saved$file <- name
            replace_run(function() restore(saved))
        }
        replace_run <- function(load) {
            if (!loaded()) return(load())
            waiting <<- load
            shiny::showModal(shiny::modalDialog(
                title = t('analysis.replace_title'),
                t('analysis.replace'),
                footer = shiny::tagList(shiny::modalButton(t('curve.cancel')),
                                        shiny::actionButton(ns('replace'), t('analysis.replace_confirm'),
                                                            class = 'btn-primary'))
            ))
        }
        restore <- function(saved) {
            plate(NULL)
            # The same file loaded again is restored again
            imports <<- imports + 1
            saved$id <- imports
            saved$differences <- analysis_differences(saved)
            analysis(saved)
            shiny::updateTextInput(session, 'analyte', value = saved$analyte)
            session$sendCustomMessage('linapp-clear-file', ns('file'))
        }
        shiny::observeEvent(input$replace, {
            shiny::removeModal()
            shiny::req(waiting)
            load <- waiting
            waiting <<- NULL
            load()
        })
        shiny::observeEvent(input$analysis_file, open_analysis(input$analysis_file$datapath, input$analysis_file$name))
        lapply(demo_analyses(lang), function(demo) {
            shiny::observeEvent(input[[paste0('demo_', demo$id)]], open_analysis(demo$path, demo$title))
        })
        # A new data file is a new analysis, and so is the plate filled in on the Template step
        plate <- shiny::reactiveVal(NULL)
        shiny::observeEvent(input$file, {
            plate(NULL)
            analysis(NULL)
        })
        if (!is.null(filled)) {
            shiny::observeEvent(filled(), {
                new <- filled()
                replace_run(function() {
                    analysis(NULL)
                    plate(new)
                    session$sendCustomMessage('linapp-clear-file', ns('file'))
                })
            })
        }
        shiny::observeEvent(analysis(), {
            saved <- analysis()
            if (is.null(saved)) {
                if (identical(input$tabs, 'comments')) bslib::nav_select('tabs', 'data')
                return(bslib::nav_hide('tabs', 'comments'))
            }
            shiny::updateTextAreaInput(session, 'comments', value = saved$report$comments)
            # The data stay in view: the sub-tab of the comments only appears
            bslib::nav_show('tabs', 'comments')
            bslib::nav_select('tabs', 'data')
        }, ignoreNULL = FALSE)

        loaded <- shiny::reactive(!is.null(analysis()) || !is.null(plate()) || !is.null(input$file))
        imported <- shiny::reactive({
            saved <- analysis()
            if (!is.null(saved)) {
                shiny::req(chosen())
                return(list(data = saved$data, problems = attr(saved$data, 'problems'), error = NULL))
            }
            if (!is.null(plate())) {
                shiny::req(chosen())
                return(list(data = plate()$data, problems = attr(plate()$data, 'problems'), error = NULL))
            }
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
                                  shiny::p(t(if (is.null(plate())) 'data.no_type' else 'data.no_type_filled'))))
            }
            if (loaded()) return(NULL)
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
                shiny::p(class = 'text-muted', shiny::icon('file'), ' ', source_name()),
                data_summary_ui(data_counts(d), 'well' %in% names(d), lang)
            )
        })
        # Of an imported analysis: its file and the data file it was made from
        source_name <- function() {
            saved <- analysis()
            if (is.null(saved) && !is.null(plate())) return(tr('import.filled', lang, time = plate()$time))
            if (is.null(saved)) return(input$file$name)
            text <- tr('analysis.from_file', lang, file = saved$file)
            if (nzchar(saved$source$name)) paste0(text, ' \u00b7 ', t('analysis.source'), saved$source$name) else text
        }
        # This version calculates otherwise than the one that saved the analysis
        output$differences <- shiny::renderUI({
            saved <- analysis()
            if (length(saved$differences) == 0) return(NULL)
            shiny::div(class = 'alert alert-warning',
                       shiny::strong(tr('analysis.differences', lang, version = saved$app_version)),
                       shiny::tags$ul(lapply(message_text(saved$differences, lang), shiny::tags$li)))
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

        # The name and the sum of the file are those of the data file, also for an analysis saved again
        state <- shiny::reactive({
            d <- tryCatch(valid(), error = function(e) NULL)
            if (is.null(d)) return(NULL)
            saved <- analysis()
            source <- if (!is.null(saved)) {
                saved$source
            } else if (!is.null(plate())) {
                list(name = t('import.filled_source'), md5 = '')
            } else {
                list(name = or(input$file$name, ''), md5 = unname(tools::md5sum(input$file$datapath)))
            }
            list(source = source, data = d, analyte = analyte())
        })

        list(data = data, file = shiny::reactive(input$file), analyte = analyte, sheets = sheets, state = state)
    })
}


#' Menu of the Example Analyses
#'
#' @param ns Namespace function of the import module.
#' @param lang Language code.
#'
#' @return A drop-down button with an entry per example (see
#'   [demo_analyses()]), each an action link `demo_<id>`; `NULL` without
#'   examples.
#' @keywords internal
demo_menu_ui <- function(ns, lang) {
    demos <- demo_analyses(lang)
    if (length(demos) == 0) return(NULL)
    shiny::div(
        class = 'dropdown demo-menu',
        shiny::tags$button(type = 'button', class = 'btn btn-outline-primary w-100 dropdown-toggle',
                           `data-bs-toggle` = 'dropdown', `aria-expanded` = 'false',
                           shiny::icon('flask-vial'), ' ', tr('analysis.demo', lang)),
        shiny::tags$ul(class = 'dropdown-menu w-100', lapply(demos, function(d) {
            shiny::tags$li(shiny::actionLink(ns(paste0('demo_', d$id)), d$title, class = 'dropdown-item'))
        }))
    )
}


#' Field of the Technical Comments
#'
#' The comments have a sub-tab on the Report step and, for an imported
#' analysis, on the Data import step. Both fields show the same text: what is
#' typed in one is copied to the other in the browser (see `analysis-file.js`).
#'
#' @param id Namespaced id of the input.
#' @param lang Language code.
#' @param ... Elements under the field.
#'
#' @return A shiny tag.
#' @keywords internal
comments_ui <- function(id, lang, ...) {
    field <- shiny::textAreaInput(id, NULL, rows = 18, width = '100%', resize = 'vertical',
                                  placeholder = tr('analysis.comments_placeholder', lang))
    shiny::div(class = 'step-view comments-sync',
               shiny::p(class = 'text-muted', tr('analysis.comments_help', lang)), field, ...)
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

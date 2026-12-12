# Report step (Shiny module): experiment details, short/detailed report preview, technical comments, Word/PDF/
# Excel exports and the analysis file (analysis_file.R).
# Key: mod_report_ui(), mod_report_server(). Builds blocks with report_blocks() (report.R).

#' Report Step Module
#'
#' The sidebar holds the experiment (date chosen with a calendar, title,
#' operator and plate), the type of the report (short or detailed) and the
#' downloads: the report as Word or PDF (see [write_report()],
#' [write_report_pdf()]) and all the tables of the app in one workbook (see
#' [write_tables_xlsx()]), and the analysis file, from which the Data import
#' step restores the run (see [analysis_file]); the main area shows a preview
#' of the report built from the same blocks as the files (see
#' [report_blocks()]) and, on a sub-tab of its own, the technical comments.
#' The comments are saved in the analysis file and, when asked for, end the
#' first page of the report.
#'
#' The analysis file can be downloaded once data are loaded, whatever locks
#' the other exports: it saves the work, not a result. An imported analysis
#' fills the fields of the step; a new data file after it clears them, as they
#' described another run.
#'
#' @param id Module id.
#' @param lang Language code.
#' @param curve List of reactives returned by [mod_curve_server()].
#' @param summary List of reactives returned by [mod_summary_server()]: the
#'   table of the technical replicates, the tables of the dilutions, those of
#'   the exploratory values and the assessment of the samples.
#' @param rounding Reactive from [mod_rounding_server()]: the rounding of the
#'   concentrations in the tables of the report (see [round_result()]).
#' @param criteria_type Reactive: the code of the type of analysis (see
#'   [analysis_types()]); the criteria of a custom type end the report.
#' @param sheets List of reactives, each giving the sheets of a step for the
#'   workbook of all tables (see [table_sheet()]), in the order of the steps.
#' @param analysis Reactive with the imported analysis, `NULL` for none.
#' @param state List of functions, each giving the sections of a step for the
#'   analysis file (see [collect_analysis()]).
#'
#' @name mod_report
#' @keywords internal
NULL

#' @rdname mod_report
mod_report_ui <- function(id, lang) {
    ns <- shiny::NS(id)
    t <- function(key) tr(key, lang)

    sidebar <- step_sidebar(
        sidebar_group(
            t('report.group_title'), 'heading',
            shiny::dateInput(ns('date'), t('report.date'), value = Sys.Date(), format = 'dd.mm.yyyy',
                             language = lang, weekstart = 1, width = '100%'),
            shiny::textAreaInput(ns('title'), t('report.title'), placeholder = t('report.title_placeholder'),
                                 rows = 2, width = '100%', resize = 'vertical'),
            shiny::textInput(ns('operator'), t('report.operator'), placeholder = t('report.operator_placeholder'),
                             width = '100%'),
            shiny::textInput(ns('plate'), t('report.plate'), placeholder = t('report.plate_placeholder'),
                             width = '100%')
        ),
        sidebar_group(
            t('report.type'), 'file-lines',
            shiny::radioButtons(ns('type'), NULL,
                                choiceNames = list(with_tooltip(t('report.type_short'), t('report.type_short_help')),
                                                   with_tooltip(t('report.type_detailed'),
                                                                t('report.type_detailed_help'))),
                                choiceValues = c('short', 'detailed'), selected = 'short')
        ),
        sidebar_group(
            t('results.export'), 'file-export',
            shiny::uiOutput(ns('download_ui'))
        ),
        sidebar_group(
            with_tooltip(t('analysis.group'), t('analysis.download_help')), 'box-archive',
            shiny::uiOutput(ns('analysis_ui'))
        )
    )

    main <- bslib::navset_card_underline(
        id = ns('tabs'),
        full_screen = TRUE,
        bslib::nav_panel(t('report.preview'), value = 'preview', icon = shiny::icon('file-lines'),
                         shiny::div(class = 'report-preview', shiny::uiOutput(ns('preview')))),
        bslib::nav_panel(t('analysis.comments'), value = 'comments', icon = shiny::icon('comment'),
                         comments_ui(ns('comments'), lang,
                                     shiny::checkboxInput(ns('comments_in_report'), t('analysis.comments_in_report'),
                                                          value = FALSE, width = '100%')))
    )

    bslib::layout_sidebar(sidebar = sidebar, main)
}

#' @rdname mod_report
mod_report_server <- function(id, lang, curve, summary, rounding = shiny::reactive(list(fun = signif, par = 3)),
                              criteria_type = shiny::reactive('none'), sheets = list(),
                              analysis = shiny::reactive(NULL), state = list()) {
    shiny::moduleServer(id, function(input, output, session) {
        type <- shiny::reactive(if (is.null(input$type)) 'short' else input$type)
        # The date of the experiment; today until the calendar answers or when it is cleared
        date <- shiny::reactive({
            d <- input$date
            if (length(d) != 1 || is.na(d)) Sys.Date() else as.Date(d)
        })
        text_input <- function(x) if (is.null(x)) '' else x

        # The fields of an imported analysis; empty again when a new data file ends it
        shiny::observeEvent(analysis(), {
            saved <- analysis()$report
            shiny::updateDateInput(session, 'date', value = or(saved$date, Sys.Date()))
            shiny::updateTextAreaInput(session, 'title', value = or(saved$title, ''))
            shiny::updateTextInput(session, 'operator', value = or(saved$operator, ''))
            shiny::updateTextInput(session, 'plate', value = or(saved$plate, ''))
            shiny::updateTextAreaInput(session, 'comments', value = or(saved$comments, ''))
            shiny::updateCheckboxInput(session, 'comments_in_report', value = isTRUE(saved$comments_in_report))
            if (!is.null(saved)) shiny::updateRadioButtons(session, 'type', selected = saved$type)
        }, ignoreNULL = FALSE, ignoreInit = TRUE)

        plot <- shiny::reactive({
            args <- curve$plot_args()
            # The report shows the calibration accepted by the user (refitted without excluded points)
            get_plots(curve$result(), xtitle = args$xtitle, ytitle = args$ytitle,
                      plot.theme = report_theme(), lang = lang, show_original = FALSE)
        })

        blocks <- shiny::reactive({
            r <- curve$result()
            assessment <- summary$assessment()
            sample_warnings <- if (is.null(assessment)) list() else assessment$warnings
            tables <- quality_tables(r$quality, lang)
            # The dilutions as in the result summary: the samples compared, then each dilution
            shown <- if (!is.null(summary$tables)) summary$tables()
            tables$samples <- NULL
            tables$dilution <- shown$dilution
            tables$dilution_detail <- shown$dilution_detail
            wells <- localize_result(round_result(r$result, rounding()$fun, rounding()$par), lang)
            # In the exploration mode the wells give a table of C and one of C.est, as do the replicates and dilutions
            wells <- report_result_tables(wells)
            estimates <- if (!is.null(wells$estimates) && !is.null(summary$estimates)) summary$estimates()
            units <- if (is.null(curve$units)) '' else curve$units()
            report_blocks(type(),
                          date = as.character(date()),
                          title = text_input(input$title),
                          operator = text_input(input$operator),
                          plate = text_input(input$plate),
                          analyte = analyte_of(curve),
                          comments = if (isTRUE(input$comments_in_report)) text_input(input$comments),
                          method = tr(paste0('model.', curve$model()), lang),
                          scale = tr(scale_key(curve$model()), lang),
                          # The weighting is stated only when the fit is weighted
                          weights = if (!identical(curve$weights(), 'none')) weight_labels(curve$weights(), lang),
                          background = r$background,
                          at_blank = blank_rule_text(r, lang),
                          exploration = exploration_lines(r, lang, units),
                          units = units,
                          calibration_status = verdict_text(r, lang, units),
                          diagnostics = report_run_diagnostics(r, criteria_type(), assessment, lang),
                          equation = model_equation_text(r$fit),
                          curve_stats = curve_stat_lines(r, lang),
                          criteria = if (identical(criteria_type(), 'custom')) r$quality$criteria,
                          model_table = curve$coef_table(),
                          result_table = abbreviate_columns(wells$result),
                          est_table = abbreviate_columns(wells$estimates),
                          means_table = summary$table(),
                          est_means_table = estimates$replicates,
                          est_dilution_table = estimates$dilution,
                          qc_table = abbreviate_columns(localize_result(
                              round_result(r$qc, rounding()$fun, rounding()$par, r$quality$qc$wells$bias.limit), lang)),
                          exclusions = exclusions_table(r$exclusions, lang),
                          comparison = comparison_table(curve$comparison(), lang),
                          quality = list(summary = quality_summary(r, lang, sample_warnings),
                                         tables = tables),
                          notes = c(curve$notes(), message_text(sample_warnings, lang)),
                          lang = lang,
                          exclusion_effect = curve$effect_tables())
        })

        output$preview <- shiny::renderUI({
            plot_ui <- function(block) {
                height <- if (is.null(block$height)) '260px' else paste0(round(block$height * 120), 'px')
                shiny::plotOutput(session$ns('plot'), height = height)
            }
            report_preview(blocks(), plot_ui, lang)
        })
        output$plot <- shiny::renderPlot(plot())

        output$download_ui <- shiny::renderUI({
            ready <- is.null(curve$export_lock())
            shiny::div(class = 'd-grid gap-2',
                       export_button_ui(session$ns('download'), tr('report.download', lang), 'file-word', ready,
                                        class = 'btn-word'),
                       export_button_ui(session$ns('download_pdf'), tr('report.download_pdf', lang), 'file-pdf',
                                        ready, class = 'btn-danger'),
                       export_button_ui(session$ns('download_tables'), tr('report.download_tables', lang),
                                        'file-excel', ready, class = 'btn-success'),
                       shiny::helpText(tr('report.tables_help', lang)))
        })
        report_file <- function(ext) export_filename(date(), analyte_of(curve), paste0('report_', type()), ext)
        observe_locked_export(input, 'download', lang, curve$export_lock)
        observe_locked_export(input, 'download_pdf', lang, curve$export_lock)
        observe_locked_export(input, 'download_tables', lang, curve$export_lock)
        output$download <- shiny::downloadHandler(
            filename = function() report_file('docx'),
            content = function(file) {
                shiny::req(is.null(curve$export_lock()))
                shiny::withProgress(message = tr('report.preparing', lang), value = 0.5,
                                    write_report(blocks(), file, plot()))
            }
        )
        output$download_pdf <- shiny::downloadHandler(
            filename = function() report_file('pdf'),
            content = function(file) {
                shiny::req(is.null(curve$export_lock()))
                shiny::withProgress(message = tr('report.preparing', lang), value = 0.5,
                                    write_report_pdf(blocks(), file, plot()))
            }
        )
        # The run as it is: the data are enough, whether or not a curve can be fitted
        run <- shiny::reactive({
            out <- collect_analysis(state)
            if (is.null(out$data)) return(NULL)
            out$report <- list(date = as.character(date()), title = text_input(input$title),
                               operator = text_input(input$operator), plate = text_input(input$plate),
                               type = type(), comments = text_input(input$comments),
                               comments_in_report = isTRUE(input$comments_in_report))
            out
        })
        output$analysis_ui <- shiny::renderUI({
            ready <- !is.null(tryCatch(run(), error = function(e) NULL))
            button <- if (ready) {
                shiny::downloadButton(session$ns('download_analysis'), tr('analysis.download', lang),
                                      icon = shiny::icon('floppy-disk'), class = 'btn-analysis w-100')
            } else {
                shiny::tags$button(type = 'button', class = 'btn btn-analysis w-100', disabled = NA,
                                   shiny::icon('floppy-disk'), ' ', tr('analysis.download', lang))
            }
            shiny::div(class = 'd-grid gap-2', button, shiny::helpText(tr('analysis.download_note', lang)))
        })
        output$download_analysis <- shiny::downloadHandler(
            filename = function() export_filename(date(), analyte_of(curve), 'analysis', 'json'),
            content = function(file) {
                out <- run()
                shiny::req(out)
                out$check <- analysis_check(tryCatch(curve$result(), error = function(e) NULL))
                write_analysis(out, file, lang)
            }
        )
        # The tables of the steps in their order; the legend of the abbreviations last
        all_sheets <- shiny::reactive({
            out <- unlist(lapply(sheets, function(s) tryCatch(s(), error = function(e) NULL)), recursive = FALSE)
            out <- Filter(Negate(is.null), out)
            legend <- vapply(out, function(s) identical(s$name, tr('abbr.sheet', lang)), TRUE)
            c(out[!legend], out[legend])
        })
        output$download_tables <- shiny::downloadHandler(
            filename = function() export_filename(date(), analyte_of(curve), 'tables', 'xlsx'),
            content = function(file) {
                shiny::req(is.null(curve$export_lock()))
                shiny::withProgress(message = tr('report.preparing', lang), value = 0.5,
                                    write_tables_xlsx(all_sheets(), file, lang))
            }
        )

        blocks
    })
}

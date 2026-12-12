# Result summary step (Shiny module): sample assessment tables, dilution linearity, QC, extra columns.
# Key: sample_tables(), mod_summary_ui(), mod_summary_server() -> sheets and tables for the report.

#' Result Summary Step Module
#'
#' The sidebar holds the additional columns of the data shown in the tables
#' (only those that can be hidden, see [hideable_columns()]; shown when there
#' are some), the acceptance criteria of the samples (for reference: they are
#' set by the type of analysis, see [mod_criteria]) and the download.
#' The main area shows only the analyses the design of the experiment allows
#' (see [sample_design()]), one table on a tab:
#' * the samples (`conc`, the sample result), with a sub-tab for the technical
#'   replicates (one row per sample at one dilution, their precision against
#'   the limit) when a set is planned in two or more wells, and one for the
#'   agreement between dilutions when a sample is measured at two or more
#'   dilutions (see [assess_samples()]). A design with neither is said so in
#'   place of the sub-tabs: the concentrations are on the Results step;
#' * the exploratory values (`conc.est`), with the same sub-tabs, shown when
#'   the exploration mode is on or a well has a value beyond the sample result
#'   (see [assess_estimates()]), and the design allows one of the analyses;
#'   without a value beyond the result it says so;
#' * the quality controls, when the plate has some, also without a value;
#' * the infographics of the samples.
#'
#' @param id Module id.
#' @param lang Language code.
#' @param curve List of reactives returned by [mod_curve_server()].
#' @param rounding Reactive from [mod_rounding_server()].
#' @param analysis Reactive with the imported analysis (see [analysis_file]),
#'   `NULL` for none: its hidden columns are restored.
#'
#' @return `mod_summary_server()` returns a list of reactives: `table` (the
#'   table of the technical replicates of the sample result, see
#'   [quality_tables()]), `tables` (the tables of the sample result as
#'   exported, see [sample_tables()]), `estimates` (the same tables of the
#'   exploratory values, `NULL` without values beyond the sample result, see
#'   [assess_estimates()]), `assessment` (see [assess_samples()]),
#'   `warnings` (translated warnings of the samples), `sheets` (the tables
#'   the design allows, with all their columns, for the workbook of all
#'   tables, see [table_sheet()]) and `state` (the hidden columns, for the
#'   analysis file, see [collect_analysis()]).
#' @name mod_summary
#' @keywords internal
NULL


#' Tables of a Sample Assessment
#'
#' Every technical replicate set is shown: a set without a value (no well
#' within the accepted range for the sample result, no value from the curve
#' for the exploratory values) says why in its precision, so that a sample
#' measured without a result is not mistaken for a sample not measured. Every
#' sample measured at two or more dilutions is listed among the dilutions:
#' one whose dilutions cannot be compared says why (no value at any dilution,
#' or fewer than two with a value), and the dilutions not compared are listed
#' in the details with the reason (see [dilution_detail_rows()]). The
#' assessment itself is not changed.
#'
#' @param assessment Output of [assess_samples()] or [assess_estimates()].
#' @param criteria See [qc_criteria()].
#' @param lang Language code.
#' @param highlight,rounding,hide See [quality_tables()].
#'
#' @return A list with `replicates` (one row per set), `dilution` (one row per
#'   sample; `NULL` when no sample is measured at two or more dilutions) and
#'   `dilution_detail` (one row per sample and dilution, see
#'   [quality_tables()]); `NULL` without an assessment.
#' @keywords internal
sample_tables <- function(assessment, criteria, lang = 'en', highlight = FALSE, rounding = NULL, hide = NULL) {
    if (is.null(assessment) || is.null(assessment$samples) || nrow(assessment$samples) == 0) return(NULL)
    tables <- quality_tables(list(samples = assessment$samples, sets = assessment$sets,
                                  dilution = assessment$dilution, dilution_na = assessment$dilution_na,
                                  criteria = criteria),
                             lang, highlight = highlight, rounding = rounding, hide = hide)
    list(replicates = tables$samples, dilution = tables$dilution, dilution_detail = tables$dilution_detail)
}


#' @rdname mod_summary
mod_summary_ui <- function(id, lang) {
    ns <- shiny::NS(id)
    t <- function(key) tr(key, lang)

    sidebar <- step_sidebar(
        # The additional columns are hidden on the screen and in the download, not in the report
        shiny::conditionalPanel(
            "output.has_columns == 'TRUE'", ns = ns,
            sidebar_group(with_tooltip(t('results.columns'), t('summary.columns_help')), 'table-columns',
                          shiny::checkboxGroupInput(ns('columns'), NULL, choices = character(0)),
                          shiny::uiOutput(ns('columns_fixed')))
        ),
        mod_criteria_view_ui('criteria', lang, 'samples'),
        sidebar_group(
            t('results.export'), 'file-excel',
            shiny::uiOutput(ns('download_ui'))
        )
    )

    main <- bslib::navset_card_underline(
        id = ns('tabs'),
        full_screen = TRUE,
        bslib::nav_panel(
            t('summary.tab_final'), value = 'final',
            shiny::div(class = 'step-view', shiny::uiOutput(ns('final')))
        ),
        bslib::nav_panel(
            t('summary.tab_estimates'), value = 'estimates',
            shiny::div(class = 'step-view', shiny::uiOutput(ns('estimates')))
        ),
        bslib::nav_panel(
            t('quality.section_qc'), value = 'qc',
            shiny::div(class = 'step-view', shiny::tableOutput(ns('qc_table')))
        ),
        bslib::nav_panel(
            t('summary.tab_infographics'), value = 'infographics',
            shiny::div(class = 'step-view', shiny::uiOutput(ns('infographics')))
        )
    )

    bslib::layout_sidebar(sidebar = sidebar, main)
}

#' @rdname mod_summary
mod_summary_server <- function(id, lang, curve, rounding, analysis = shiny::reactive(NULL)) {
    shiny::moduleServer(id, function(input, output, session) {
        ns <- session$ns
        t <- function(key, ...) tr(key, lang, ...)
        result <- shiny::reactive(curve$result()$result)
        criteria <- shiny::reactive(curve$result()$quality$criteria)

        # The sample result (C) and the exploratory values (C.est), each on its technical replicate sets
        assessment <- shiny::reactive({
            r <- curve$result()
            assess_samples(r$result, r$calibration_range, r$quality$criteria)
        })
        estimates <- shiny::reactive({
            r <- curve$result()
            assess_estimates(r$result, r$calibration_range, r$quality$criteria)
        })
        warnings <- shiny::reactive(message_text(assessment()$warnings, lang))
        # The analyses the design allows (none before a result is calculated)
        design <- shiny::reactive({
            r <- tryCatch(curve$result(), error = function(e) NULL)
            sample_design(r$result, r$qc)
        })
        analysable <- shiny::reactive(design()$replicates || design()$dilutions)
        # The exploratory values are expected once the exploration mode is on, also when none goes beyond the result
        exploring <- shiny::reactive(isTRUE(tryCatch(curve$result()$explore, error = function(e) NULL)))

        # The tab of the exploratory values appears when the exploration mode is on (or a well has a value beyond the
        # result) and the design allows an analysis of them, that of the quality controls when the plate has some,
        # whatever their values (both hidden before a result is calculated); repeated once the browser has set up
        # the tabs, so that a message sent before is not lost
        shiny::observe({
            input$tabs
            values <- tryCatch(estimates(), error = function(e) NULL)
            show <- function(tab, shown) if (shown) bslib::nav_show('tabs', tab) else bslib::nav_hide('tabs', tab)
            show('estimates', (!is.null(values) || exploring()) && analysable())
            show('qc', design()$qc)
        })

        # Additional columns of the data that can be hidden: a column unticked by the user stays unticked,
        # also when it is offered again after a change of the data; the others are shown
        extra <- shiny::reactive(hideable_columns(tryCatch(assessment()$samples, error = function(e) NULL)))
        offered <- shiny::reactiveVal(character(0))
        unticked <- shiny::reactiveVal(character(0))
        offer <- function(columns) {
            offered(columns)
            shiny::updateCheckboxGroupInput(session, 'columns', choices = columns,
                                            selected = setdiff(columns, unticked()))
        }
        shiny::observeEvent(extra(), {
            columns <- or(extra()$hideable, character(0))
            if (!identical(columns, offered())) offer(columns)
        }, ignoreNULL = FALSE)
        shiny::observeEvent(analysis(), {
            unticked(analysis()$view$summary_hidden)
            if (length(offered()) > 0) offer(offered())
        })
        # Read from the browser only: nothing ticked hides every column offered
        shiny::observeEvent(input$columns, {
            unticked(union(setdiff(unticked(), offered()), setdiff(offered(), input$columns)))
        }, ignoreNULL = FALSE, ignoreInit = TRUE)
        hidden <- shiny::reactive(intersect(offered(), unticked()))
        # Not on the page: read by the condition of the group, hence sent also while hidden
        output$has_columns <- shiny::renderText(length(extra()$hideable) > 0)
        shiny::outputOptions(output, 'has_columns', suspendWhenHidden = FALSE)
        output$columns_fixed <- shiny::renderUI({
            fixed <- extra()$fixed
            if (length(fixed) > 0) {
                shiny::div(class = 'small text-muted',
                           t('summary.columns_fixed', columns = paste(fixed, collapse = ', ')))
            }
        })

        # Shown with the values failing the criteria highlighted; exported and reported plain. The report keeps
        # every column
        tables <- function(a, highlight, hide = NULL) sample_tables(a, criteria(), lang, highlight, rounding(), hide)
        final_marked <- shiny::reactive(tables(assessment(), TRUE, hidden()))
        final_plain <- shiny::reactive(tables(assessment(), FALSE))
        estimates_marked <- shiny::reactive(tables(estimates(), TRUE, hidden()))
        qc_table <- shiny::reactive(quality_tables(list(qc = curve$result()$quality$qc), lang)$qc)

        empty_state <- function(key = 'summary.no_samples', icon = 'vials') {
            shiny::div(class = 'empty-state', shiny::icon(icon, class = 'fa-2x'), shiny::p(t(key)))
        }
        # The warnings of the sample result on the sub-tab they are about; the others above the sub-tabs
        warnings_of <- function(part) {
            keys <- list(replicates = c('quality.warn_cv', 'quality.warn_single', 'quality.warn_withheld'),
                         dilutions = 'quality.warn_dilution')
            w <- tryCatch(assessment()$warnings, error = function(e) list())
            key <- vapply(w, function(m) m$key, '')
            pick <- if (part == 'general') !key %in% unlist(keys) else key %in% keys[[part]]
            notes_ui(message_text(w[pick], lang), lang)
        }
        # The sub-tabs the design allows, one table on each (the deviations of the dilutions collapsed under
        # their agreement); a design without any says so. The sub-tab chosen is kept when the view is rebuilt
        tabs_ui <- function(x, prefix, warn) {
            if (is.null(x)) return(empty_state())
            d <- design()
            if (!d$replicates && !d$dilutions) {
                return(shiny::tagList(if (warn) warnings_of('general'), empty_state('summary.design_none', 'ruler')))
            }
            cr <- criteria()
            panels <- list()
            if (d$replicates) {
                panels <- c(panels, list(bslib::nav_panel(
                    with_tooltip(t('summary.replicates_table'),
                                 t('summary.replicates_help', cv = cr$sample_cv, cv_edge = cr$sample_cv_edge),
                                 placement = 'bottom'),
                    value = 'replicates',
                    if (warn) warnings_of('replicates'),
                    shiny::tableOutput(ns(paste0(prefix, '_replicates'))))))
            }
            if (d$dilutions) {
                panels <- c(panels, list(bslib::nav_panel(
                    with_tooltip(t('summary.dilution_table'),
                                 t('summary.dilution_table_help', bias = cr$dilution_bias, cv = cr$dilution_cv),
                                 placement = 'bottom'),
                    value = 'dilutions',
                    if (warn) warnings_of('dilutions'),
                    if (is.null(x$dilution)) empty_state('summary.no_dilution_values')
                    else shiny::tableOutput(ns(paste0(prefix, '_dilution'))),
                    if (!is.null(x$dilution_detail)) {
                        shiny::tags$details(class = 'std-points',
                                            shiny::tags$summary(with_tooltip(t('summary.dilution_detail'),
                                                                             t('summary.dilution_detail_help',
                                                                               bias = cr$dilution_bias))),
                                            shiny::tableOutput(ns(paste0(prefix, '_dilution_detail'))))
                    })))
            }
            id <- paste0(prefix, '_view')
            shiny::tagList(
                if (warn) warnings_of('general'),
                if (!d$replicates) shiny::p(class = 'text-muted small', t('summary.design_no_replicates')),
                if (!d$dilutions) shiny::p(class = 'text-muted small', t('summary.design_no_dilutions')),
                do.call(bslib::navset_underline, c(list(id = ns(id), selected = shiny::isolate(input[[id]])), panels))
            )
        }
        html_table <- function(x) shiny::renderTable(x(), na = '', sanitize.text.function = function(s) s)

        output$final <- shiny::renderUI(tabs_ui(final_marked(), 'final', warn = TRUE))
        output$final_replicates <- html_table(function() final_marked()$replicates)
        output$final_dilution <- html_table(function() final_marked()$dilution)
        output$final_dilution_detail <- html_table(function() final_marked()$dilution_detail)
        output$estimates <- shiny::renderUI({
            if (is.null(estimates())) return(empty_state('summary.estimates_none', 'equals'))
            tabs_ui(estimates_marked(), 'estimates', warn = FALSE)
        })
        output$estimates_replicates <- html_table(function() estimates_marked()$replicates)
        output$estimates_dilution <- html_table(function() estimates_marked()$dilution)
        output$estimates_dilution_detail <- html_table(function() estimates_marked()$dilution_detail)
        # Rendered while the details are collapsed, so that they open at once
        for (name in c('final_dilution_detail', 'estimates_dilution_detail')) {
            shiny::outputOptions(output, name, suspendWhenHidden = FALSE)
        }
        output$qc_table <- shiny::renderTable(qc_table(), na = '')

        # Infographics: one group per technical replicate set --------------------
        figure <- shiny::reactive({
            a <- assessment()
            if (is.null(a$samples)) return(NULL)
            # The additional columns unticked by the user are left out of the labels, as from the tables
            sample_figure_data(result(), a$samples, technical_columns(result()), a$included, hide = hidden())
        })

        output$infographics <- shiny::renderUI({
            a <- assessment()
            if (is.null(a$samples)) return(empty_state())
            qc <- curve$result()$quality$qc
            cr <- criteria()
            n_groups <- nrow(a$samples)
            # The plots of the dilutions and the QC side by side share the height
            height <- paste0(dilution_plot_height(dilution_samples(a$dilution)), 'px')
            shiny::tagList(
                samples_tiles_ui(a, qc, lang),
                quantification_ui(result()$flag, lang, help = t('samples.quant_help')),
                shiny::div(class = 'infographic',
                           shiny::div(class = 'infographic-title',
                                      with_tooltip(t('samples.figure_title'), t('samples.figure_help'))),
                           shiny::plotOutput(ns('groups_plot'), height = paste0(groups_plot_height(n_groups), 'px')),
                           samples_legend_ui(lang)),
                shiny::fluidRow(
                    shiny::column(6, shiny::div(
                        class = 'infographic',
                        shiny::div(class = 'infographic-title',
                                   with_tooltip(t('quality.section_dilution'),
                                                t('summary.dilution_help', bias = cr$dilution_bias,
                                                  cv = cr$dilution_cv))),
                        if (is.null(a$dilution)) shiny::p(class = 'text-muted small mb-0', t('samples.no_dilution'))
                        else shiny::plotOutput(ns('dilution_plot'), height = height))),
                    shiny::column(6, shiny::div(
                        class = 'infographic',
                        shiny::div(class = 'infographic-title',
                                   with_tooltip(t('quality.section_qc'), t('samples.qc_help'))),
                        if (is.null(qc)) shiny::p(class = 'text-muted small mb-0', t('samples.no_qc'))
                        else shiny::plotOutput(ns('qc_plot'), height = height)))
                )
            )
        })
        output$groups_plot <- shiny::renderPlot({
            shiny::req(figure())
            plot_sample_groups(figure(), lang)
        })
        output$dilution_plot <- shiny::renderPlot({
            a <- assessment()
            shiny::req(a$dilution)
            plot_dilution_linearity(a$dilution, criteria(), lang, hide = hidden())
        })
        output$qc_plot <- shiny::renderPlot({
            qc <- curve$result()$quality$qc
            shiny::req(qc)
            plot_qc_accuracy(qc, lang)
        })

        output$download_ui <- shiny::renderUI(
            export_button_ui(ns('download'), t('summary.download'), 'download', is.null(curve$export_lock())))
        observe_locked_export(input, 'download', lang, curve$export_lock)
        output$download <- shiny::downloadHandler(
            filename = function() export_filename(Sys.Date(), analyte_of(curve), 'summary', 'xlsx'),
            content = function(file) {
                shiny::req(is.null(curve$export_lock()))
                final <- tables(assessment(), FALSE, hidden())
                est <- tables(estimates(), FALSE, hidden())
                sheets <- list(final$replicates, final$dilution, final$dilution_detail, qc_table(),
                               est$replicates, est$dilution, est$dilution_detail)
                names(sheets) <- c(t('summary.sheet_replicates'), t('summary.sheet_dilution'),
                                   t('summary.sheet_dilution_detail'), t('quality.section_qc'),
                                   t('summary.sheet_replicates_est'), t('summary.sheet_dilution_est'),
                                   t('summary.sheet_dilution_detail_est'))
                sheets <- Filter(Negate(is.null), sheets)
                # A workbook needs a sheet: without sample wells, an empty one
                if (length(sheets) == 0) sheets <- stats::setNames(list(data.frame()), t('summary.sheet_replicates'))
                openxlsx::write.xlsx(sheets, file, rowNames = FALSE, overwrite = TRUE)
            }
        )

        # The tables the design allows, as the sub-tabs; one expected without a value says why
        sheets <- shiny::reactive({
            d <- tryCatch(design(), error = function(e) NULL)
            if (is.null(d)) return(list())
            no_values <- t('export.no_values')
            part <- function(x, suffix, none = NULL) {
                if (is.null(x)) return(list())
                key <- function(name) paste0('summary.sheet_', name, suffix)
                why <- function(default) if (is.null(none)) default else none
                c(if (d$replicates) {
                      list(table_sheet(t(key('replicates')), x$replicates, TRUE, absent = why(no_values)))
                  },
                  if (d$dilutions) {
                      list(table_sheet(t(key('dilution')), x$dilution, TRUE,
                                       absent = why(t('summary.no_dilution_values'))),
                           table_sheet(t(key('dilution_detail')), x$dilution_detail, TRUE))
                  })
            }
            final <- tryCatch(tables(assessment(), FALSE), error = function(e) NULL)
            values <- tryCatch(estimates(), error = function(e) NULL)
            # The exploration mode without values beyond the sample result says so on its sheets
            est <- if (!analysable()) {
                list()
            } else if (!is.null(values)) {
                part(tables(values, FALSE), '_est')
            } else if (exploring()) {
                part(list(), '_est', t('summary.estimates_none'))
            }
            qc <- tryCatch(qc_table(), error = function(e) NULL)
            c(part(final, ''), est,
              if (d$qc) list(table_sheet(t('export.sheet_qc_summary'), qc, TRUE, absent = no_values)))
        })

        list(table = shiny::reactive(final_plain()$replicates), tables = final_plain,
             estimates = shiny::reactive(tables(estimates(), FALSE)), assessment = assessment, warnings = warnings,
             sheets = sheets,
             state = shiny::reactive(list(view = list(summary_hidden = intersect(offered(), unticked())))))
    })
}

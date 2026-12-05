#' Result Summary Step Module
#'
#' The sidebar holds the additional columns of the data shown in the tables
#' (only those that can be hidden, see [hideable_columns()]; shown when there
#' are some), the acceptance criteria of the samples and the download.
#' The main area has up to three tabs:
#' * the samples (`conc`, the sample result): the technical replicates (one
#'   row per sample at one dilution, their precision against the limit), the
#'   dilution linearity (when a sample is measured at two or more dilutions)
#'   and the quality controls (see [assess_samples()]);
#' * the exploratory values (`conc.est`), with the same two tables, shown only
#'   when a well has a value beyond the sample result (see
#'   [assess_estimates()]);
#' * the infographics of the samples.
#'
#' @param id Module id.
#' @param lang Language code.
#' @param curve List of reactives returned by [mod_curve_server()].
#' @param rounding Reactive from [mod_rounding_server()].
#'
#' @return `mod_summary_server()` returns a list of reactives: `table` (the
#'   table of the technical replicates of the sample result, see
#'   [quality_tables()]), `tables` (the tables of the sample result as
#'   exported, see [sample_tables()]), `assessment` (see [assess_samples()])
#'   and `warnings` (translated warnings of the samples).
#' @name mod_summary
#' @keywords internal
NULL


#' Tables of a Sample Assessment
#'
#' Every technical replicate set is shown: a set without a value (no well
#' within the accepted range for the sample result, no value from the curve
#' for the exploratory values) says why in its precision, so that a sample
#' measured without a result is not mistaken for a sample not measured. The
#' dilutions not compared are listed in the details with the reason (see
#' [dilution_detail_rows()]). A sample whose dilutions cannot be compared is
#' listed among the dilutions only when one of its sets has a value. The
#' assessment itself is not changed.
#'
#' @param assessment Output of [assess_samples()] or [assess_estimates()].
#' @param criteria See [qc_criteria()].
#' @param lang Language code.
#' @param highlight,rounding,hide See [quality_tables()].
#'
#' @return A list with `replicates` (one row per set), `dilution` (one row per
#'   sample; `NULL` when no sample with a value is measured at two or more
#'   dilutions) and `dilution_detail` (one row per sample and dilution, see
#'   [quality_tables()]); `NULL` without an assessment.
#' @keywords internal
sample_tables <- function(assessment, criteria, lang = 'en', highlight = FALSE, rounding = NULL, hide = NULL) {
    if (is.null(assessment) || is.null(assessment$samples) || nrow(assessment$samples) == 0) return(NULL)
    samples <- assessment$samples
    with_value <- samples[samples$n.quantified > 0, , drop = FALSE]
    lost <- assessment$dilution_na
    if (!is.null(lost)) {
        lost <- lost[row_keys(lost, names(lost)) %in% row_keys(with_value, names(lost)), , drop = FALSE]
        if (nrow(lost) == 0) lost <- NULL
    }
    tables <- quality_tables(list(samples = samples, dilution = assessment$dilution, dilution_na = lost,
                                  criteria = criteria),
                             lang, highlight = highlight, rounding = rounding, hide = hide)
    list(replicates = tables$samples, dilution = tables$dilution, dilution_detail = tables$dilution_detail)
}


#' @rdname mod_summary
mod_summary_ui <- function(id, lang) {
    ns <- shiny::NS(id)
    t <- function(key) tr(key, lang)

    sidebar <- bslib::sidebar(
        width = 330,
        # The additional columns are hidden on the screen and in the download, not in the report
        shiny::conditionalPanel(
            "output.has_columns == 'TRUE'", ns = ns,
            sidebar_group(with_tooltip(t('results.columns'), t('summary.columns_help')), 'table-columns',
                          shiny::checkboxGroupInput(ns('columns'), NULL, choices = character(0)),
                          shiny::uiOutput(ns('columns_fixed')))
        ),
        mod_criteria_ui('criteria', lang, 'samples'),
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
            shiny::div(class = 'step-view',
                       shiny::uiOutput(ns('warnings')),
                       shiny::uiOutput(ns('final')),
                       shiny::uiOutput(ns('qc')))
        ),
        bslib::nav_panel(
            t('summary.tab_estimates'), value = 'estimates',
            shiny::div(class = 'step-view',
                       shiny::p(class = 'text-muted small', t('summary.estimates_note')),
                       shiny::uiOutput(ns('estimates')))
        ),
        bslib::nav_panel(
            t('summary.tab_infographics'), value = 'infographics',
            shiny::div(class = 'step-view', shiny::uiOutput(ns('infographics')))
        )
    )

    bslib::layout_sidebar(sidebar = sidebar, main)
}

#' @rdname mod_summary
mod_summary_server <- function(id, lang, curve, rounding) {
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

        # The tab of the exploratory values appears only when there are values beyond the result
        # (also hidden before a result is calculated); repeated once the browser has set up the tabs, so that
        # a message sent before is not lost
        shiny::observe({
            input$tabs
            values <- tryCatch(estimates(), error = function(e) NULL)
            if (is.null(values)) bslib::nav_hide('tabs', 'estimates') else bslib::nav_show('tabs', 'estimates')
        })

        # Additional columns of the data that can be hidden: a column unticked by the user stays unticked,
        # also when it is offered again after a change of the data; the others are shown
        extra <- shiny::reactive(hideable_columns(tryCatch(assessment()$samples, error = function(e) NULL)))
        offered <- shiny::reactiveVal(character(0))
        unticked <- shiny::reactiveVal(character(0))
        shiny::observeEvent(extra(), {
            columns <- extra()$hideable
            offered(columns)
            shiny::updateCheckboxGroupInput(session, 'columns', choices = columns,
                                            selected = setdiff(columns, unticked()))
        }, ignoreNULL = FALSE)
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
                shiny::div(class = 'small text-muted', t('summary.columns_fixed', columns = paste(fixed, collapse = ', ')))
            }
        })

        # Shown with the values failing the criteria highlighted; exported and reported plain. The report keeps
        # every column
        tables <- function(a, highlight, hide = NULL) sample_tables(a, criteria(), lang, highlight, rounding(), hide)
        final_marked <- shiny::reactive(tables(assessment(), TRUE, hidden()))
        final_plain <- shiny::reactive(tables(assessment(), FALSE))
        estimates_marked <- shiny::reactive(tables(estimates(), TRUE, hidden()))
        qc_table <- shiny::reactive(quality_tables(list(qc = curve$result()$quality$qc), lang)$qc)

        empty_state <- function(key = 'summary.no_samples') {
            shiny::div(class = 'empty-state', shiny::icon('vials', class = 'fa-2x'), shiny::p(t(key)))
        }
        # The table of the replicates (every set, those without a value with the reason, see sample_tables()),
        # then the dilutions when a sample is measured at several
        tables_ui <- function(x, prefix) {
            if (is.null(x)) return(empty_state())
            cr <- criteria()
            shiny::tagList(
                shiny::h5(class = 'mt-2', with_tooltip(t('summary.replicates_table'),
                                                       t('summary.replicates_help', cv = cr$sample_cv,
                                                         cv_edge = cr$sample_cv_edge))),
                shiny::tableOutput(ns(paste0(prefix, '_replicates'))),
                if (!is.null(x$dilution)) {
                    shiny::tagList(shiny::h5(class = 'mt-4', with_tooltip(t('summary.dilution_table'),
                                                                          t('summary.dilution_table_help',
                                                                            bias = cr$dilution_bias,
                                                                            cv = cr$dilution_cv))),
                                   shiny::tableOutput(ns(paste0(prefix, '_dilution'))))
                },
                # The deviation of each dilution from the mean over the dilutions: collapsed by default
                if (!is.null(x$dilution_detail)) {
                    shiny::tags$details(class = 'std-points',
                                        shiny::tags$summary(with_tooltip(t('summary.dilution_detail'),
                                                                         t('summary.dilution_detail_help',
                                                                           bias = cr$dilution_bias))),
                                        shiny::tableOutput(ns(paste0(prefix, '_dilution_detail'))))
                }
            )
        }
        html_table <- function(x) shiny::renderTable(x(), na = '', sanitize.text.function = function(s) s)

        output$warnings <- shiny::renderUI(notes_ui(warnings(), lang))
        output$final <- shiny::renderUI(tables_ui(final_marked(), 'final'))
        output$final_replicates <- html_table(function() final_marked()$replicates)
        output$final_dilution <- html_table(function() final_marked()$dilution)
        output$final_dilution_detail <- html_table(function() final_marked()$dilution_detail)
        output$estimates <- shiny::renderUI(tables_ui(estimates_marked(), 'estimates'))
        output$estimates_replicates <- html_table(function() estimates_marked()$replicates)
        output$estimates_dilution <- html_table(function() estimates_marked()$dilution)
        output$estimates_dilution_detail <- html_table(function() estimates_marked()$dilution_detail)
        # Rendered while the details are collapsed, so that they open at once
        for (name in c('final_dilution_detail', 'estimates_dilution_detail')) {
            shiny::outputOptions(output, name, suspendWhenHidden = FALSE)
        }

        output$qc <- shiny::renderUI({
            if (is.null(qc_table())) return(NULL)
            shiny::tagList(shiny::h5(class = 'mt-4', t('quality.section_qc')), shiny::tableOutput(ns('qc_table')))
        })
        output$qc_table <- shiny::renderTable(qc_table(), na = '')

        # Infographics: one group per technical replicate set --------------------
        figure <- shiny::reactive({
            a <- assessment()
            if (is.null(a$samples)) return(NULL)
            sample_figure_data(result(), a$samples, technical_columns(result()), a$included)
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
            plot_dilution_linearity(a$dilution, criteria(), lang)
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
            filename = function() paste0(Sys.Date(), '_summary.xlsx'),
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

        list(table = shiny::reactive(final_plain()$replicates), tables = final_plain, assessment = assessment,
             warnings = warnings)
    })
}

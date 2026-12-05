#' Results Step Module
#'
#' The sidebar holds the handling of samples outside the quantification range
#' (see [mod_quant_options]), the rounding, the columns of the table and the
#' download; the main area shows the counts of the flags of the sample wells
#' (see [flags_ui()]) and the sample results with flags as an interactive
#' table. When the plate has quality controls, the samples and the quality
#' controls are on two sub-tabs; without them there are no sub-tabs.
#'
#' @param id Module id.
#' @param lang Language code.
#' @param curve List of reactives returned by [mod_curve_server()].
#' @param by Reactive with the filling direction of the plate (`"column"` or
#'   `"row"`): the initial order of the wells.
#' @param rounding Reactive from [mod_rounding_server()]: the rounding of the
#'   concentrations shown and exported (see [round_result()]).
#'
#' @return `mod_results_server()` returns a reactive with the translated result
#'   table, with the short column names (see [column_abbreviations()]).
#' @name mod_results
#' @keywords internal
NULL

#' Columns of the Result Table in Display Order
#'
#' Identification columns first, then any additional columns, then the
#' measurement, the concentration with its interval, the recovery of a quality
#' control and the three statuses of the well (Range status, Value source,
#' Included in sample result).
#'
#' @param columns Column names.
#'
#' @return The column names reordered.
#' @keywords internal
result_columns <- function(columns) {
    first <- intersect(c('well', 'id', 'sample.name', 'sample.date'), columns)
    last <- intersect(c('dilution', 'OD', 'OD.corrected', 'conc', 'conc.est', 'conc.lower', 'conc.upper', 'recovery',
                        'flag', 'value.source', 'included'), columns)
    c(first, setdiff(columns, c(first, last)), last)
}


#' Result Table in Display Order
#'
#' @param result Well-level results (see [calculate()]).
#' @param by Filling direction: order of the wells (see [well_order()]).
#'
#' @return The table with ordered rows and columns.
#' @keywords internal
order_result <- function(result, by = 'column') {
    if (is.null(result)) return(NULL)
    if ('well' %in% names(result)) result <- result[well_order(result$well, by), , drop = FALSE]
    rownames(result) <- NULL
    result[, result_columns(names(result)), drop = FALSE]
}


#' Concentration Columns of the Interactive Tables
#'
#' Columns shown in e-notation when their values are very small or very large
#' (see [results_datatable()]): the concentrations of the Results step and the
#' QC.
#'
#' @return Character vector.
#' @keywords internal
concentration_columns <- function() {
    full <- c('conc', 'conc.est', 'conc.lower', 'conc.upper', 'nominal')
    c(full, unname(column_abbreviations()[full]))
}


#' Interactive Result Table
#'
#' Wells are sorted in the order of the plate rather than alphabetically, and
#' flags are coloured like the infographic of the flags above the table.
#' Concentrations below 1e-4 or from 1e5 in absolute value are shown in
#' e-notation (`5.41e-5` instead of `0.0000541`); the table keeps the numbers,
#' so that sorting and filtering are not affected.
#'
#' @param table Result table (see [order_result()]) with translated flags.
#' @param lang Language code.
#' @param page_length Rows per page.
#'
#' @return A DT widget.
#' @keywords internal
results_datatable <- function(table, lang, page_length = 25) {
    col_defs <- list()
    if ('well' %in% names(table)) {
        table$.order <- seq_len(nrow(table))
        well <- match('well', names(table)) - 1
        hidden <- ncol(table) - 1
        col_defs <- list(list(targets = well, orderData = hidden),
                         list(targets = hidden, visible = FALSE, searchable = FALSE))
    }
    conc <- unname(which(names(table) %in% concentration_columns() & vapply(table, is.numeric, logical(1)))) - 1
    if (length(conc) > 0) {
        col_defs <- c(col_defs, list(list(targets = as.list(conc), render = DT::JS(
            'function(data, type) {',
            '  if (type !== "display" || data === null || data === "" || isNaN(data)) return data;',
            '  var x = Number(data), a = Math.abs(x);',
            '  return x !== 0 && (a < 1e-4 || a >= 1e5) ? x.toExponential() : data;',
            '}'))))
    }
    widget <- DT::datatable(
        table, rownames = FALSE, filter = 'top', selection = 'none', style = 'auto',
        class = 'compact stripe hover',
        options = list(pageLength = page_length, lengthMenu = c(10, 25, 50, 100, 384),
                       order = list(), scrollX = TRUE, columnDefs = col_defs,
                       language = dt_language(lang))
    )
    flags <- c(FLAGS$ok, FLAGS$below, FLAGS$above, FLAGS$od_le_nc, FLAGS$no_solution, FLAGS$missing,
               FLAGS$high_cv, FLAGS$nonlinear, FLAGS$no_background, FLAGS$no_range)
    colours <- c('#1b5e20', '#ef8f00', '#1976d2', '#c62828', '#757575', '#757575', '#c62828', '#c62828', '#c62828',
                 '#c62828')
    style <- function(widget, column, values, colours) {
        if (!column %in% names(table)) return(widget)
        DT::formatStyle(widget, column, fontWeight = 'bold', whiteSpace = 'nowrap',
                        color = DT::styleEqual(values, colours))
    }
    for (column in c('flag', 'RS')) widget <- style(widget, column, translate_flags(flags, lang), colours)
    widget
}


#' Texts of the Interactive Tables
#'
#' @param lang Language code.
#'
#' @return A list of DataTables language options.
#' @keywords internal
dt_language <- function(lang) {
    t <- function(key) tr(paste0('dt.', key), lang)
    list(search = t('search'), lengthMenu = t('length_menu'), info = t('info'), infoEmpty = t('info_empty'),
         infoFiltered = t('info_filtered'), zeroRecords = t('zero_records'), emptyTable = t('zero_records'),
         paginate = list(first = t('first'), last = t('last'), `next` = t('next'), previous = t('previous')))
}


#' Options for Samples Outside the Quantification Range
#'
#' A switch turns the exploration mode on; its options are shown nested under
#' it, each level only when the choice above asks for it:
#'
#' * the extrapolation above the highest and below the lowest calibrator, both
#'   ticked when the mode is switched on;
#' * the values of the non-detects (see [substitution_methods()]): a fixed
#'   value (by default 0) for the wells with OD at or below the blank, or a
#'   value from the limit of detection (LOD/sqrt(2) or LOD/2) for the wells
#'   below the LOD, the LOD being the experimental one of the run or a known
#'   one.
#'
#' Without the mode the result holds only the values within the accepted
#' range.
#'
#' @param id Module id.
#' @param lang Language code.
#' @param lod_info Optional UI shown under the choice of the LOD (its value
#'   or why it is not used).
#'
#' @return `mod_quant_options_server()` returns a reactive list with
#'   `explore`, `extrapolate`, `lod` (a positive number, `"blank"` or
#'   `NULL`; `NULL` also for a known LOD that is not a positive number),
#'   `substitution` (`"none"` also for a fixed value that is not a number of
#'   0 or more) and `fixed_value`, the arguments of [calculate()].
#' @name mod_quant_options
#' @keywords internal
NULL

#' Labels of the Substitution Methods
#'
#' @param methods Codes (see [substitution_methods()]).
#' @param lang Language code.
#'
#' @return A list of labels, one per code.
#' @keywords internal
substitution_labels <- function(methods, lang) {
    lapply(methods, function(m) tr(paste0('results.substitution_', m), lang))
}

#' @rdname mod_quant_options
mod_quant_options_ui <- function(id, lang, lod_info = NULL) {
    ns <- shiny::NS(id)
    t <- function(key) tr(key, lang)
    # A level of the options under the choice that opens it; styled on an inner block, since a conditional
    # panel is laid out as its content (display: contents)
    nested <- function(condition, ...) {
        shiny::conditionalPanel(condition, ns = ns, shiny::div(class = 'option-level', ...))
    }
    radio <- function(name, label, values, keys, selected) {
        shiny::radioButtons(ns(name), label, choiceNames = lapply(keys, t), choiceValues = values,
                            selected = selected)
    }
    shiny::tagList(
        bslib::input_switch(ns('explore'), with_tooltip(t('results.explore'), t('results.explore_help')),
                            value = FALSE),
        nested(
            'input.explore',
            shiny::checkboxInput(ns('above'), t('results.extrapolate_above'), value = FALSE),
            shiny::checkboxInput(ns('below'), t('results.extrapolate_below'), value = FALSE),
            shiny::checkboxInput(ns('nondetects'), with_tooltip(t('results.nondetects'), t('results.nondetects_help')),
                                 value = FALSE),
            nested(
                'input.nondetects',
                shiny::radioButtons(
                    ns('nd_method'), NULL,
                    choiceNames = list(with_tooltip(t('results.nd_fixed'), t('results.nd_fixed_help')),
                                       with_tooltip(t('results.nd_lod'), t('results.nd_lod_help'))),
                    choiceValues = c('fixed', 'lod'), selected = 'fixed'),
                nested("input.nd_method == 'fixed'",
                       shiny::numericInput(ns('fixed_value'), t('results.fixed_value'), value = 0, min = 0,
                                           width = '100%')),
                nested(
                    "input.nd_method == 'lod'",
                    radio('lod_source', with_tooltip(t('results.lod'), t('results.lod_help')), c('blank', 'manual'),
                          c('results.lod_blank', 'results.lod_manual'), 'blank'),
                    shiny::conditionalPanel("input.lod_source == 'manual'", ns = ns,
                                            shiny::numericInput(ns('lod_value'), t('results.lod_value'), value = NA,
                                                                min = 0, width = '100%')),
                    lod_info,
                    radio('lod_divisor', t('results.lod_divisor'), c('lod_sqrt2', 'lod_half'),
                          c('results.substitution_lod_sqrt2', 'results.substitution_lod_half'), 'lod_sqrt2')
                )
            )
        )
    )
}

#' @rdname mod_quant_options
mod_quant_options_server <- function(id, lang = 'en') {
    shiny::moduleServer(id, function(input, output, session) {
        # The exploration starts with both extrapolations; they can be unticked afterwards
        shiny::observeEvent(input$explore, {
            if (isTRUE(input$explore)) {
                shiny::updateCheckboxInput(session, 'below', value = TRUE)
                shiny::updateCheckboxInput(session, 'above', value = TRUE)
            }
        }, ignoreInit = TRUE)

        number <- function(x, positive) {
            is.numeric(x) && length(x) == 1 && is.finite(x) && (if (positive) x > 0 else x >= 0)
        }
        shiny::reactive({
            explore <- isTRUE(input$explore)
            method <- if (!explore || !isTRUE(input$nondetects)) 'none' else
                if (identical(input$nd_method, 'lod')) {
                    if (identical(input$lod_divisor, 'lod_half')) 'lod_half' else 'lod_sqrt2'
                } else 'fixed'
            if (method == 'fixed' && !number(input$fixed_value, FALSE)) method <- 'none'
            lod <- if (method %in% c('lod_sqrt2', 'lod_half')) {
                if (identical(input$lod_source, 'manual')) {
                    if (number(input$lod_value, TRUE)) input$lod_value
                } else 'blank'
            }
            list(explore = explore,
                 extrapolate = if (explore) c(if (isTRUE(input$below)) 'below', if (isTRUE(input$above)) 'above') else
                     character(0),
                 lod = lod,
                 substitution = method,
                 fixed_value = if (method == 'fixed') input$fixed_value else 0)
        })
    })
}


#' Exploratory Values as Text
#'
#' For the report: the extrapolations, the limit of detection and its origin
#' (see [lod_text()]) and the substituted value.
#'
#' @param result Output of [calculate()].
#' @param lang Language code.
#'
#' @return A character string, or `NULL` without the exploration mode.
#' @keywords internal
exploration_text <- function(result, lang = 'en') {
    if (!isTRUE(result$explore)) return(NULL)
    ext <- result$extrapolate
    key <- if (length(ext) == 2) 'both' else if (length(ext) == 1) ext else 'none'
    parts <- tr(paste0('results.report_extrapolate_', key), lang)
    lod <- lod_text(result$lod, lang)
    if (!is.null(lod)) parts <- c(parts, lod)
    s <- result$substitution
    if (!is.null(s) && s$method != 'none') {
        where <- tr(if (isTRUE(result$lod$status == 'ok')) 'results.report_below_lod' else 'results.report_at_blank',
                    lang)
        parts <- c(parts, tr('results.report_substitution', lang, where = where,
                             method = substitution_labels(s$method, lang)[[1]], value = signif(s$value, 3)))
    }
    paste0(paste(parts, collapse = '; '), '. ', tr('results.report_not_reported', lang))
}


#' Limit of Detection Under Its Choice
#'
#' @param lod `lod` element of [calculate()], or `NULL`.
#' @param lang Language code.
#' @param digits Significant digits of the values shown.
#'
#' @return A text with the LOD and its origin, or why it is not used; `NULL`
#'   without a LOD.
#' @keywords internal
lod_text <- function(lod, lang, digits = 3) {
    if (is.null(lod)) return(NULL)
    if (lod$status != 'ok') return(tr(paste0('results.lod_status_', lod$status), lang, n = lod$n))
    value <- signif(lod$value, digits)
    if (lod$source == 'blank') {
        tr('results.lod_value_blank', lang, lod = value, n = lod$n, od = signif(lod$od, digits))
    } else {
        tr('results.lod_value_manual', lang, lod = value, od = signif(lod$od, digits))
    }
}


#' @rdname mod_results
mod_results_ui <- function(id, lang) {
    ns <- shiny::NS(id)
    t <- function(key) tr(key, lang)

    sidebar <- bslib::sidebar(
        width = 330,
        sidebar_group(
            with_tooltip(t('results.range_title'), t('results.range_help')), 'arrows-left-right',
            mod_quant_options_ui(ns('options'), lang, lod_info = shiny::uiOutput(ns('lod_info'))),
            collapsible = TRUE,
            # The state of the exploration stays visible when the group is folded
            badge = shiny::span(class = 'sidebar-group-badge badge rounded-pill',
                                `data-display-if` = sprintf("input['%s']", shiny::NS(ns('options'), 'explore')),
                                t('results.explore_on'))
        ),
        sidebar_group(with_tooltip(t('rounding.title'), t('rounding.help')), 'calculator',
                      mod_rounding_ui('rounding', lang)),
        sidebar_group(
            t('results.columns'), 'table-columns',
            shiny::checkboxGroupInput(ns('columns'), NULL, choices = character(0))
        ),
        sidebar_group(
            t('results.export'), 'file-excel',
            shiny::uiOutput(ns('download_ui'))
        )
    )

    main <- bslib::card(
        full_screen = TRUE,
        bslib::card_header(t('tab.results')),
        bslib::card_body(
            shiny::div(
                class = 'step-view',
                shiny::uiOutput(ns('notes')),
                shiny::uiOutput(ns('view'))
            )
        )
    )

    bslib::layout_sidebar(sidebar = sidebar, main)
}

#' @rdname mod_results
mod_results_server <- function(id, lang, curve, by = shiny::reactive('column'),
                               rounding = shiny::reactive(list(fun = signif, par = 3))) {
    shiny::moduleServer(id, function(input, output, session) {
        ns <- session$ns

        # Rounded for display and export only: the statuses are assessed at full precision
        shown <- function(tab, bias_limit = NULL) {
            r <- rounding()
            abbreviate_columns(order_result(localize_result(round_result(tab, r$fun, r$par, bias_limit), lang), by()))
        }
        full <- shiny::reactive(shown(curve$result()$result))
        qc <- shiny::reactive(shown(curve$result()$qc, curve$result()$quality$qc$wells$bias.limit))

        # Column choices follow the data: a column unticked by the user stays unticked, the others are
        # shown, also one that comes back (C.est when the exploration is switched on again)
        offered <- shiny::reactiveVal(character(0))
        unticked <- shiny::reactiveVal(character(0))
        shiny::observeEvent(names(full()), {
            columns <- names(full())
            if (length(offered()) > 0) {
                unticked(union(setdiff(unticked(), input$columns), setdiff(offered(), input$columns)))
            }
            offered(columns)
            shiny::updateCheckboxGroupInput(session, 'columns', choices = columns,
                                            selected = setdiff(columns, unticked()))
        })

        # No choice (before the first update, or nothing ticked): all columns
        table <- shiny::reactive({
            out <- full()
            if (is.null(input$columns)) return(out)
            out[, intersect(names(out), input$columns), drop = FALSE]
        })

        output$notes <- shiny::renderUI(notes_ui(curve$notes(), lang))
        output$lod_info <- shiny::renderUI({
            text <- lod_text(tryCatch(curve$result()$lod, error = function(e) NULL), lang)
            if (!is.null(text)) shiny::div(class = 'lod-info small text-muted', text)
        })
        # Counts of the flags: the same whatever the options for out-of-range samples
        output$flags <- shiny::renderUI(flags_ui(curve$result()$result$flag, lang))
        output$table <- DT::renderDT(results_datatable(table(), lang))
        output$legend <- shiny::renderUI(abbreviations_ui(names(table()), lang))
        output$qc_table <- DT::renderDT(results_datatable(qc(), lang, page_length = 10))
        output$qc_legend <- shiny::renderUI(abbreviations_ui(names(qc()), lang))

        # The quality controls on a sub-tab of their own, only when the plate has some; the sub-tab chosen
        # is kept when the view is rebuilt
        has_qc <- shiny::reactive(!is.null(tryCatch(curve$result()$qc, error = function(e) NULL)))
        output$view <- shiny::renderUI({
            samples <- shiny::tagList(shiny::uiOutput(ns('flags')), DT::DTOutput(ns('table')),
                                      shiny::uiOutput(ns('legend')))
            if (!has_qc()) return(samples)
            bslib::navset_underline(
                id = ns('view_tabs'), selected = shiny::isolate(input$view_tabs),
                bslib::nav_panel(tr('results.tab_samples', lang), value = 'samples', samples),
                bslib::nav_panel(tr('results.qc', lang), value = 'qc',
                                 DT::DTOutput(ns('qc_table')), shiny::uiOutput(ns('qc_legend')))
            )
        })

        output$download_ui <- shiny::renderUI(
            export_button_ui(ns('download'), tr('results.download', lang), 'download', is.null(curve$export_lock())))
        observe_locked_export(input, 'download', lang, curve$export_lock)
        output$download <- shiny::downloadHandler(
            filename = function() paste0(Sys.Date(), '_result_table.xlsx'),
            content = function(file) {
                shiny::req(is.null(curve$export_lock()))
                sheets <- list(table())
                names(sheets) <- tr('tab.results', lang)
                if (!is.null(qc())) sheets[[tr('results.qc', lang)]] <- qc()
                # On a sheet of its own: rows under the table would break its import and filters
                legend <- abbreviations_table(c(names(table()), names(qc())), lang)
                if (!is.null(legend)) sheets[[tr('abbr.sheet', lang)]] <- legend
                openxlsx::write.xlsx(sheets, file, rowNames = FALSE, overwrite = TRUE)
            }
        )

        table
    })
}

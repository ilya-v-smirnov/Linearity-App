# Results step (Shiny module): handling of samples outside the quantification range (mod_quant_options),
# interactive result table (DT) and exports.
# Key: results_datatable(), mod_quant_options_server(), mod_results_server(), lod_text().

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
#'   concentrations shown in the table and in the cells of the workbook (see
#'   [value_formats()]); the values themselves keep full precision.
#' @param analysis Reactive with the imported analysis (see [analysis_file]),
#'   `NULL` for none: its hidden columns are restored.
#'
#' @return `mod_results_server()` returns a list of reactives: `table` (the
#'   translated result table at full precision with the columns chosen, with
#'   the short column names, see [column_abbreviations()]), `sheets` (the
#'   tables with all their columns and the legend, for the workbook of all
#'   tables, see [table_sheet()]) and `state` (the hidden columns, for the
#'   analysis file, see [collect_analysis()]).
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


#' Display of the Numbers of an Interactive Table
#'
#' @param fun `"signif"` or `"round"` (see [value_formats()]).
#' @param digits Significant digits or decimals of the whole column, or
#'   `NULL` with `column`.
#' @param column Index (0-based) of a hidden column with the digits of each
#'   row.
#'
#' @return A JavaScript render function: the cell shown rounded, as in the
#'   workbooks (see [excel_formats()]), with its value kept for sorting and
#'   filtering.
#' @keywords internal
number_render_js <- function(fun, digits = NULL, column = NULL) {
    n <- if (is.null(column)) as.character(as.integer(digits)) else sprintf('Number(row[%d])', column)
    body <- if (fun == 'round') {
        c('  if (n >= 0) return x.toFixed(n);',
          '  var f = Math.pow(10, -n);',
          '  return String(Math.round(x / f) * f);')
    } else {
        c('  var v = Number(x.toPrecision(n)), a = Math.abs(v);',
          '  if (v === 0) return v.toFixed(Math.max(0, n - 1));',
          '  if (a < 1e-4 || a >= 1e5) return v.toExponential(n - 1);',
          '  return v.toFixed(Math.max(0, n - 1 - Math.floor(Math.log10(a) + 1e-9)));')
    }
    DT::JS(c('function(data, type, row) {',
             '  if (type !== "display" || data === null || data === "" || isNaN(data)) return data;',
             sprintf('  var x = Number(data), n = %s;', n),
             body,
             '}'))
}


#' Interactive Result Table
#'
#' Wells are sorted in the order of the plate rather than alphabetically, and
#' flags are coloured like the infographic of the flags above the table. The
#' table keeps the numbers at full precision, so that sorting and filtering
#' work on the exact values; the cells show them rounded (see
#' [value_formats()]): `0.0000541` with three significant digits reads
#' `5.41e-5`.
#'
#' @param table Result table (see [order_result()]) with translated flags.
#' @param lang Language code.
#' @param page_length Rows per page.
#' @param formats Display formats named by the column names of `table` (see
#'   [value_formats()]); `NULL` shows the values as they are.
#'
#' @return A DT widget.
#' @keywords internal
results_datatable <- function(table, lang, page_length = 25, formats = NULL) {
    formats <- formats[intersect(names(formats), names(table))]
    shown <- names(table)
    if ('well' %in% shown) table$.order <- seq_len(nrow(table))
    # Digits that differ between the rows (the recovery) are read from a hidden column
    for (col in names(formats)) {
        if (length(formats[[col]]$digits) > 1) table[[paste0('.digits.', col)]] <- formats[[col]]$digits
    }
    index <- function(col) match(col, names(table)) - 1
    col_defs <- list()
    if ('well' %in% shown) col_defs <- list(list(targets = index('well'), orderData = index('.order')))
    for (col in names(formats)) {
        f <- formats[[col]]
        render <- if (length(f$digits) > 1) number_render_js(f$fun, column = index(paste0('.digits.', col)))
                  else number_render_js(f$fun, f$digits)
        col_defs <- c(col_defs, list(list(targets = index(col), render = render)))
    }
    extra <- setdiff(names(table), shown)
    if (length(extra) > 0) {
        col_defs <- c(col_defs, list(list(targets = as.list(index(extra)), visible = FALSE, searchable = FALSE)))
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
    colours <- c('#2f7d44', '#b26a00', '#3f7cbb', '#c4473f', '#757575', '#757575', '#c4473f', '#c4473f', '#c4473f',
                 '#c4473f')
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
#' @param analysis Reactive with the imported analysis (see [analysis_file]),
#'   `NULL` for none: its options are restored.
#'
#' @return `mod_quant_options_server()` returns a reactive list with
#'   `explore`, `extrapolate`, `lod` (a positive number, `"blank"` or
#'   `NULL`; `NULL` also for a known LOD that is not a positive number),
#'   `substitution` (`"none"` also for a fixed value that is not a number of
#'   0 or more) and `fixed_value`, the arguments of [calculate()], and
#'   `inputs`, the values of the inputs (see [quant_options()]).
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
mod_quant_options_server <- function(id, lang = 'en', analysis = shiny::reactive(NULL)) {
    shiny::moduleServer(id, function(input, output, session) {
        # The extrapolations of an imported analysis, kept from the start of the exploration below
        restored <- NULL
        shiny::observeEvent(analysis(), {
            o <- analysis()$options
            if (o$explore && !isTRUE(input$explore)) restored <<- o
            bslib::update_switch('explore', value = o$explore, session = session)
            for (name in c('above', 'below', 'nondetects')) {
                shiny::updateCheckboxInput(session, name, value = o[[name]])
            }
            for (name in c('nd_method', 'lod_source', 'lod_divisor')) {
                shiny::updateRadioButtons(session, name, selected = o[[name]])
            }
            for (name in c('fixed_value', 'lod_value')) shiny::updateNumericInput(session, name, value = o[[name]])
        })
        # The exploration starts with both extrapolations; they can be unticked afterwards
        shiny::observeEvent(input$explore, {
            if (isTRUE(input$explore)) {
                shiny::updateCheckboxInput(session, 'below', value = or(restored$below, TRUE))
                shiny::updateCheckboxInput(session, 'above', value = or(restored$above, TRUE))
            }
            restored <<- NULL
        }, ignoreInit = TRUE)

        shiny::reactive(quant_options(input))
    })
}


#' Exploratory Values in the Report
#'
#' One line for each choice of the exploration mode: the direction of the
#' extrapolation; the non-detects (below the LOD, or with a signal at or
#' below the background when the value is fixed or the LOD is not used;
#' without a value when none is assigned); the LOD and its origin, or why
#' it is not used, when a value from it was chosen; the value given to the
#' non-detects.
#'
#' @param result Output of [calculate()].
#' @param lang Language code.
#' @param unit Concentration unit appended to the LOD and the value (e.g.
#'   `"nM"`); empty for none.
#' @param digits Significant digits of the values shown.
#'
#' @return A list of `line` blocks (see [report_blocks()]), or `NULL` without
#'   the exploration mode.
#' @keywords internal
exploration_lines <- function(result, lang = 'en', unit = '', digits = 3) {
    if (!isTRUE(result$explore)) return(NULL)
    line <- function(key, value) list(type = 'line', label = tr(key, lang), value = value)
    unit <- if (length(unit) == 1 && nzchar(unit)) paste0(' ', unit) else ''
    ext <- result$extrapolate
    key <- if (length(ext) == 2) 'both' else if (length(ext) == 1) ext else 'none'
    lod <- result$lod
    s <- result$substitution
    substituted <- !is.null(s) && s$method != 'none'
    nondetects <- if (!substituted) 'report.nd_none' else
        if (isTRUE(lod$status == 'ok')) 'results.report_below_lod' else 'results.report_at_blank'
    lod_value <- if (!is.null(lod)) {
        if (lod$status != 'ok') tr(paste0('results.lod_status_', lod$status), lang, n = lod$n) else
            tr(if (lod$source == 'blank') 'report.lod_blank' else 'report.lod_manual', lang,
               lod = paste0(signif(lod$value, digits), unit), n = lod$n, od = signif(lod$od, digits))
    }
    c(list(line('report.extrapolation', tr(paste0('report.extrapolate_', key), lang)),
           line('report.nondetects', tr(nondetects, lang))),
      if (!is.null(lod_value)) list(line('report.lod', lod_value)),
      if (substituted) {
          list(line('report.nd_value', tr('report.nd_value_text', lang,
                                          method = substitution_labels(s$method, lang)[[1]],
                                          value = paste0(signif(s$value, digits), unit))))
      })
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

    sidebar <- step_sidebar(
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
                               rounding = shiny::reactive(list(fun = signif, par = 3)),
                               analysis = shiny::reactive(NULL)) {
    shiny::moduleServer(id, function(input, output, session) {
        ns <- session$ns

        # The values at full precision, as the statuses were assessed on them; the formats round only what the
        # table and the workbook show (see value_formats()), named by the short column names
        shown <- function(tab, bias_limit = NULL) {
            if (is.null(tab)) return(NULL)
            r <- rounding()
            if ('recovery' %in% names(tab)) tab$.digits <- recovery_digits(tab$recovery, bias_limit)
            out <- order_result(localize_result(tab, lang), by())
            formats <- value_formats(out, r$fun, r$par)
            out$.digits <- NULL
            short <- short_columns(names(out))
            names(formats) <- short[match(names(formats), names(out))]
            list(table = abbreviate_columns(out), formats = formats)
        }
        full_shown <- shiny::reactive(shown(curve$result()$result))
        qc_shown <- shiny::reactive(shown(curve$result()$qc, curve$result()$quality$qc$wells$bias.limit))
        full <- shiny::reactive(full_shown()$table)
        qc <- shiny::reactive(qc_shown()$table)

        # Column choices follow the data: a column unticked by the user stays unticked, the others are
        # shown, also one that comes back (C.est when the exploration is switched on again)
        offered <- shiny::reactiveVal(character(0))
        unticked <- shiny::reactiveVal(character(0))
        offer <- function(columns) {
            offered(columns)
            shiny::updateCheckboxGroupInput(session, 'columns', choices = columns,
                                            selected = setdiff(columns, unticked()))
        }
        shiny::observeEvent(names(full()), {
            if (!identical(names(full()), offered())) offer(names(full()))
        })
        # Read from the browser only, so that a choice on its way is not taken for a change by the user
        shiny::observeEvent(input$columns, {
            unticked(union(setdiff(unticked(), offered()), setdiff(offered(), input$columns)))
        }, ignoreNULL = FALSE, ignoreInit = TRUE)
        shiny::observeEvent(analysis(), {
            unticked(analysis()$view$results_hidden)
            if (length(offered()) > 0) offer(offered())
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
        output$table <- DT::renderDT(results_datatable(table(), lang, formats = full_shown()$formats))
        output$legend <- shiny::renderUI(abbreviations_ui(names(table()), lang))
        output$qc_table <- DT::renderDT(results_datatable(qc(), lang, page_length = 10, formats = qc_shown()$formats))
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
            filename = function() export_filename(Sys.Date(), analyte_of(curve), 'result_table', 'xlsx'),
            content = function(file) {
                shiny::req(is.null(curve$export_lock()))
                sheets <- list(table())
                names(sheets) <- tr('tab.results', lang)
                formats <- list(full_shown()$formats)
                names(formats) <- names(sheets)
                if (!is.null(qc())) {
                    sheets[[tr('results.qc', lang)]] <- qc()
                    formats[[tr('results.qc', lang)]] <- qc_shown()$formats
                }
                # On a sheet of its own: rows under the table would break its import and filters
                legend <- abbreviations_table(c(names(table()), names(qc())), lang)
                if (!is.null(legend)) sheets[[tr('abbr.sheet', lang)]] <- legend
                # The cells keep the values at full precision and show them rounded
                write_result_xlsx(sheets, formats, file)
            }
        )

        # All the columns; the quality controls when the plate has some, also without a value
        sheets <- shiny::reactive({
            qc_sheet <- if (has_qc()) {
                table_sheet(tr('export.sheet_qc_wells', lang), qc(), filter = TRUE, formats = qc_shown()$formats,
                            absent = tr('export.no_values', lang))
            }
            legend <- abbreviations_table(c(names(full()), names(qc())), lang)
            list(table_sheet(tr('tab.results', lang), full(), filter = TRUE, formats = full_shown()$formats),
                 qc_sheet,
                 table_sheet(tr('abbr.sheet', lang), legend))
        })

        list(table = table, sheets = sheets,
             state = shiny::reactive(list(view = list(results_hidden = intersect(offered(), unticked())))))
    })
}

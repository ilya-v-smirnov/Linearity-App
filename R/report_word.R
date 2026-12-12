# Output of the report: Word document (officer/flextable), preview in the app, save entry point.
# Key: report_params_flextable(), write_report(), report_preview(), save_report().
# PDF output: report_pdf.R; called from mod_report.R.

#' Parameters of a Report Section for Word
#'
#' The labels in one column and the values, in bold, in the other: a table
#' without lines, so that the values are aligned under each other and a
#' long value wraps within its column.
#'
#' With `status` (the run diagnostics of the first page) the labels are in
#' bold and the values plain, with the status word that begins a value
#' coloured (see [report_status_parts()]).
#'
#' @param items The `items` of a `params` block (see [report_blocks()]).
#' @param status Whether the block is the table of the run diagnostics.
#' @param font Font family (the PDF report uses one installed, see
#'   [pdf_fonts()]).
#'
#' @return A flextable.
#' @keywords internal
report_params_flextable <- function(items, status = FALSE, font = 'Aptos') {
    data <- data.frame(label = vapply(items, `[[`, '', 'label'), value = vapply(items, `[[`, '', 'value'))
    ft <- flextable::flextable(data)
    ft <- flextable::delete_part(ft, part = 'header')
    ft <- flextable::border_remove(ft)
    ft <- flextable::font(ft, fontname = font, part = 'all')
    ft <- flextable::fontsize(ft, size = 11, part = 'all')
    ft <- flextable::bold(ft, j = 1, bold = FALSE)
    ft <- flextable::bold(ft, j = 2, bold = TRUE)
    ft <- flextable::align(ft, align = 'left', part = 'all')
    ft <- flextable::valign(ft, valign = 'top', part = 'all')
    ft <- flextable::padding(ft, padding.top = 1, padding.bottom = 1, padding.left = 0, padding.right = 8)
    if (isTRUE(status)) {
        ft <- flextable::bold(ft, j = 1, bold = TRUE)
        ft <- flextable::bold(ft, j = 2, bold = FALSE)
        for (i in seq_along(items)) {
            parts <- report_status_parts(items[[i]])
            if (is.null(parts)) next
            emph <- officer::fp_text(font.family = font, font.size = 11, bold = TRUE, color = parts$color)
            plain <- officer::fp_text(font.family = font, font.size = 11)
            ft <- flextable::compose(ft, i = i, j = 'value',
                       value = flextable::as_paragraph(flextable::as_chunk(parts$label, props = emph),
                                                       flextable::as_chunk(parts$rest, props = plain)))
        }
        ft <- flextable::width(ft, j = 1:2, width = c(1.65, 18 / 2.54 - 1.65))
        return(flextable::set_table_properties(ft, layout = 'fixed', opts_word = list(split = FALSE)))
    }
    # The labels on one line each; the values take the rest of the page (18 cm) and wrap when longer
    widths <- flextable::dim_pretty(ft)$widths
    ft <- flextable::width(ft, j = 1:2, width = c(widths[1], min(widths[2], 18 / 2.54 - widths[1])))
    flextable::set_table_properties(ft, layout = 'fixed')
}


#' Write the Report to Word
#'
#' An A4 page with margins of 2 cm (top), 2.5 cm (bottom) and 1.5 cm (left and
#' right); the text in Aptos, the tables in Aptos Narrow (see
#' [report_flextable()]); the operator and the plate in the page header.
#'
#' @param blocks Output of [report_blocks()].
#' @param file Output `.docx` path.
#' @param plot Plot from [get_plots()] for the `plot` block.
#'
#' @return The path, invisibly.
#' @keywords internal
write_report <- function(blocks, file, plot) {
    font <- function(size, ...) officer::fp_text(font.size = size, font.family = 'Aptos', ...)
    styles <- list(
        date = list(text = font(11, underlined = TRUE), par = officer::fp_par(padding.bottom = 10)),
        title = list(text = font(12, bold = TRUE),
                     par = officer::fp_par(text.align = 'center', padding.bottom = 8, padding.top = 8)),
        heading = list(text = font(11, bold = TRUE),
                       par = officer::fp_par(padding.bottom = 4, padding.top = 12, keep_with_next = TRUE)),
        subheading = list(text = font(11, bold = TRUE, italic = TRUE),
                          par = officer::fp_par(padding.bottom = 4, padding.top = 8, keep_with_next = TRUE)),
        # The name of a table, centred above it
        caption = list(text = font(11, italic = TRUE),
                       par = officer::fp_par(text.align = 'center', padding.bottom = 3, padding.top = 10,
                                             keep_with_next = TRUE))
    )
    norm_text <- font(11)
    bold_text <- font(11, bold = TRUE)
    small_text <- font(10)
    plain <- officer::fp_par(padding.bottom = 2)
    # A line right under a table
    spaced <- officer::fp_par(padding.top = 6, padding.bottom = 2)
    # The empty line before a table stays with it
    before_table <- officer::fp_par(padding.bottom = 2, keep_with_next = TRUE)
    compact_heading <- officer::fp_par(padding.top = 6, padding.bottom = 2, keep_with_next = TRUE)
    styled <- function(style, text, compact = FALSE) {
        prop <- if (compact) compact_heading else styles[[style]]$par
        officer::fpar(officer::ftext(text, styles[[style]]$text), fp_p = prop)
    }
    cm <- function(x) x / 2.54

    # The operator and the plate in the page header, on one line
    header_items <- unlist(lapply(Filter(function(b) b$type == 'page_header', blocks), `[[`, 'items'),
                           recursive = FALSE)
    header <- if (length(header_items) > 0) {
        runs <- unlist(lapply(seq_along(header_items), function(i) {
            item <- header_items[[i]]
            c(if (i > 1) list(officer::ftext('    ', small_text)),
              list(officer::ftext(item$label, small_text), officer::ftext(item$value, font(10, bold = TRUE))))
        }), recursive = FALSE)
        officer::block_list(do.call(officer::fpar, c(runs, list(fp_p = officer::fp_par(text.align = 'right')))))
    }
    # The page and the number of pages, as fields that Word updates
    footer <- officer::block_list(officer::fpar(officer::run_word_field('PAGE', prop = small_text),
                                                officer::ftext('/', small_text),
                                                officer::run_word_field('NUMPAGES', prop = small_text),
                                                fp_p = officer::fp_par(text.align = 'right')))
    section <- officer::prop_section(
        page_size = officer::page_size(orient = 'portrait', width = cm(21), height = cm(29.7)),
        page_margins = officer::page_mar(top = cm(2), bottom = cm(2.5), left = cm(1.5), right = cm(1.5),
                                         header = cm(1.25), footer = cm(1.25), gutter = 0),
        header_default = header,
        footer_default = footer,
        type = 'continuous')

    report <- officer::read_docx()
    previous <- ''
    types <- vapply(blocks, `[[`, '', 'type')
    for (i in seq_along(blocks)) {
        block <- blocks[[i]]
        # A page ending with a text (the comments of the first page) breaks within its last line: a break on a
        # line of its own would not fit on a full page and leave the next one empty
        breaks <- block$type == 'text' && identical(types[i + 1], 'page_break')
        # A table right under its caption has no empty line between them
        spacer <- function(r) {
            if (previous == 'caption') r else officer::body_add_fpar(r, officer::fpar(fp_p = before_table))
        }
        report <- switch(
            block$type,
            date = , heading = , subheading = , caption = {
                officer::body_add_fpar(report, styled(block$type, block$text, isTRUE(block$compact)))
            },
            title = {
                # Each line of a title written on several lines
                lines <- strsplit(block$text, '\r?\n')[[1]]
                if (length(lines) == 0) lines <- ''
                runs <- unlist(lapply(seq_along(lines), function(i) {
                    c(if (i > 1) list(officer::run_linebreak()), list(officer::ftext(lines[i], styles$title$text)))
                }), recursive = FALSE)
                officer::body_add_fpar(report, do.call(officer::fpar, c(runs, list(fp_p = styles$title$par))))
            },
            line = officer::body_add_fpar(report, officer::fpar(officer::ftext(block$label, norm_text),
                                                                officer::ftext(block$value, bold_text),
                                                                fp_p = if (isTRUE(block$space)) spaced else plain)),
            strong = officer::body_add_fpar(report, officer::fpar(officer::ftext(block$text, bold_text),
                                                                  fp_p = if (isTRUE(block$space)) spaced else plain)),
            text = {
                runs <- c(list(officer::ftext(block$text, norm_text)), if (breaks) list(officer::run_pagebreak()))
                officer::body_add_fpar(report, do.call(officer::fpar, c(runs, list(fp_p = plain))))
            },
            legend = officer::body_add_fpar(report, officer::fpar(officer::ftext(block$text, small_text),
                                                                  fp_p = officer::fp_par(padding.top = 6))),
            # The statistics of the fit, centred under the plot and a little larger than the text
            metrics = officer::body_add_fpar(report, officer::fpar(officer::ftext(block$text, font(11.5)),
                                                                   fp_p = officer::fp_par(text.align = 'center',
                                                                                          padding.top = 4))),
            list = Reduce(function(r, item) {
                officer::body_add_fpar(r, officer::fpar(officer::ftext(paste('-', item), norm_text), fp_p = plain))
            }, block$items, report),
            page_break = if (previous == 'text') report else officer::body_add_break(report),
            plot = officer::body_add_gg(report, plot, width = 7,
                                       height = if (is.null(block$height)) 3.2 else block$height),
            params = flextable::body_add_flextable(report, report_params_flextable(block$items, block$status),
                                                   align = 'left'),
            table = {
                width <- if (is.null(block$width)) 0 else block$width
                ft <- report_flextable(block$data, block$merge, width)
                flextable::body_add_flextable(spacer(report), ft,
                                             align = if (is.null(block$align)) 'left' else block$align)
            },
            report
        )
        previous <- block$type
    }
    report <- officer::body_set_default_section(report, section)
    print(report, target = file)
    invisible(file)
}


#' Preview of the Report
#'
#' An HTML page with the blocks of the report; long tables are cut.
#'
#' @param blocks Output of [report_blocks()].
#' @param plot_output UI of the plot, or a function taking its report block and returning the UI.
#' @param lang Language code.
#' @param max_rows Rows of a table shown in the preview.
#'
#' @return A shiny tag.
#' @keywords internal
report_preview <- function(blocks, plot_output, lang = 'en', max_rows = 8) {
    html_table <- function(data) {
        shown <- utils::head(data, max_rows)
        cell <- function(x) if (is.na(x)) '' else format(x)
        shiny::tagList(
            shiny::div(class = 'report-table-wrap', shiny::tags$table(
                class = 'table table-sm report-table',
                shiny::tags$thead(shiny::tags$tr(lapply(names(shown), shiny::tags$th))),
                shiny::tags$tbody(lapply(seq_len(nrow(shown)), function(i) {
                    shiny::tags$tr(lapply(shown[i, , drop = TRUE], function(x) shiny::tags$td(cell(x))))
                }))
            )),
            if (nrow(data) > max_rows) {
                shiny::p(class = 'report-more', tr('report.more_rows', lang, n = nrow(data) - max_rows))
            }
        )
    }
    parts <- lapply(blocks, function(block) {
        switch(block$type,
               page_header = shiny::div(class = 'report-page-header', lapply(block$items, function(item) {
                   shiny::span(item$label, shiny::strong(item$value))
               })),
               date = shiny::p(class = 'report-date', block$text),
               title = shiny::div(class = 'report-title',
                                  lapply(strsplit(block$text, '\r?\n')[[1]], shiny::div)),
               heading = shiny::div(class = 'report-heading', block$text),
               subheading = shiny::div(class = 'report-subheading', block$text),
               caption = shiny::div(class = 'report-caption', block$text),
               params = shiny::tags$table(class = 'report-params',
                   shiny::tags$tbody(lapply(block$items, function(item) {
                       if (!isTRUE(block$status)) {
                           shiny::tags$tr(shiny::tags$td(item$label), shiny::tags$td(shiny::strong(item$value)))
                       } else {
                           status <- report_status_parts(item)
                           value <- if (is.null(status)) {
                               item$value
                           } else {
                               shiny::tagList(shiny::strong(style = paste0('color: ', status$color), status$label),
                                              status$rest)
                           }
                           shiny::tags$tr(shiny::tags$td(shiny::strong(item$label)), shiny::tags$td(value))
                       }
                   }))),
               line = shiny::p(block$label, shiny::strong(block$value)),
               strong = shiny::p(shiny::strong(block$text)),
               text = shiny::p(block$text),
               legend = shiny::p(class = 'report-legend', block$text),
               metrics = shiny::p(class = 'report-metrics', block$text),
               list = shiny::tags$ul(lapply(block$items, shiny::tags$li)),
               page_break = shiny::tags$hr(),
               plot = if (is.function(plot_output)) plot_output(block) else plot_output,
               table = shiny::div(class = if (identical(block$align, 'center')) 'report-center',
                                  html_table(block$data)),
               NULL)
    })
    shiny::div(class = 'report-page', parts)
}


#' Save the Word Report
#'
#' @param file Output `.docx` path.
#' @param date Analysis date (`"YYYY-MM-DD"`).
#' @param title Experiment title; it may have several lines.
#' @param operator,plate Optional operator and plate, shown in the page header.
#' @param analyte Optional analyte, shown under the title.
#' @param comments Optional technical comments, shown at the end of the first
#'   page; they may have several lines.
#' @param plot Plot from [get_plots()].
#' @param method Calibration method (text shown in the report).
#' @param scale Scale of the fit (text shown in the detailed report).
#' @param weights Weighting (text shown in the report), or `NULL` to leave it
#'   out (no weighting).
#' @param background The `background` element of [calculate()] (see
#'   [background_lines()]), or `NULL`.
#' @param at_blank Rule for a signal at or below the background (text shown
#'   in the report, see `blank_rule_text()`); `NULL` for none (log10 scales).
#' @param equation Equation of the model (text shown before its coefficients,
#'   see `model_equation_text()`), or `NULL`.
#' @param exploration The exploratory values of the result table: `line`
#'   blocks (see `exploration_lines()`), or `NULL` without them.
#' @param units Units of concentration (text shown first in the parameters of
#'   the calibration), or `NULL`.
#' @param curve_stats The statistics of the fit shown after the equation:
#'   `line` blocks (see `curve_stat_lines()`), or `NULL`.
#' @param criteria The acceptance criteria of a custom type of analysis (a
#'   `lin_criteria` object, shown after the legend, see `criteria_table()`),
#'   or `NULL` for none.
#' @param calibration_status The status of the calibration on the first page
#'   of the short report (see `verdict_text()`), or `NULL`.
#' @param diagnostics The run diagnostics of the first page (see
#'   `report_run_diagnostics()`); required.
#' @param exclusions Optional table of standard points excluded by the user.
#' @param exclusion_effect Optional tables comparing the calibration on all
#'   standards with the refitted one (see [exclusion_effect_tables()]).
#' @param comparison Optional table comparing the calibration models.
#' @param quality Optional quality assessment: a list with `summary` (from
#'   `quality_summary()`) and `tables` (from [quality_tables()]).
#' @param model_table Coefficients table from [get_coef_ci()].
#' @param result_table Sample results (in the exploration mode without the
#'   exploratory values, see [report_result_tables()]).
#' @param est_table Exploratory values of the wells (see
#'   [report_result_tables()]), or `NULL` without the exploration mode.
#' @param means_table Optional aggregated results.
#' @param est_means_table,est_dilution_table The technical replicates and the
#'   agreement between dilutions of the exploratory values (see
#'   [sample_tables()]); `NULL` without exploratory values beyond the sample
#'   result.
#' @param qc_table Optional quality control results.
#' @param notes Character vector of warnings.
#' @param lang Language of the report headings.
#' @param type `"detailed"` (default) or `"short"` (see [report_blocks()]).
#'
#' @return Called for its side effect.
#' @export
save_report <- function(file,
                        date,
                        title,
                        plot,
                        method,
                        scale = NULL,
                        weights = NULL,
                        background = NULL,
                        at_blank = NULL,
                        equation = NULL,
                        model_table,
                        result_table,
                        means_table = NULL,
                        qc_table = NULL,
                        exclusions = NULL,
                        comparison = NULL,
                        quality = NULL,
                        notes = character(0),
                        lang = 'en',
                        type = 'detailed',
                        exclusion_effect = NULL,
                        operator = NULL,
                        plate = NULL,
                        exploration = NULL,
                        units = NULL,
                        calibration_status = NULL,
                        est_table = NULL,
                        est_means_table = NULL,
                        est_dilution_table = NULL,
                        curve_stats = NULL,
                        criteria = NULL,
                        diagnostics = NULL,
                        analyte = NULL,
                        comments = NULL) {
    blocks <- report_blocks(type, date = date, title = title, method = method, scale = scale, weights = weights,
                            background = background, at_blank = at_blank, equation = equation,
                            model_table = model_table, result_table = result_table, means_table = means_table,
                            qc_table = qc_table, exclusions = exclusions, comparison = comparison,
                            quality = quality, notes = notes, lang = lang, exclusion_effect = exclusion_effect,
                            operator = operator, plate = plate, exploration = exploration, units = units,
                            calibration_status = calibration_status, est_table = est_table,
                            est_means_table = est_means_table, est_dilution_table = est_dilution_table,
                            curve_stats = curve_stats, criteria = criteria, diagnostics = diagnostics,
                            analyte = analyte, comments = comments)
    write_report(blocks, file, plot)
}

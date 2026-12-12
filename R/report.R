# Content of the report: report_blocks() builds the list of blocks (short or detailed) that is written
# to Word (report_word.R), to PDF (report_pdf.R) and shown as the preview in the app.
# Key: report_blocks(). Pieces: report_diagnostics.R (diagnostic page), report_tables.R (tables, codes).

#' Content of the Report
#'
#' The report is a list of blocks; the same blocks are written to Word
#' ([write_report()]) and shown as a preview in the app ([report_preview()]).
#'
#' Both reports open with the same first page: the run diagnostics (the
#' analyte, the status of the run, the background, the calibration, the model,
#' the units, the quality controls and the samples with a result, see
#' [report_run_diagnostics()]), the plot with the statistics of the fit and,
#' when there are a few, the levels of the quality controls; the technical
#' comments, when given, end this page, a `text` block per line. Then:
#'
#' * `short`: the standard curve (the equation and the coefficients, the
#'   standard wells excluded by the user, the standard levels that deviate
#'   from the plan of the wells when there are any), the quality controls
#'   when they did not fit on the first page, the sample
#'   results, and the result summary: the technical replicates and the
#'   agreement between dilutions;
#' * `detailed`: the analysis parameters, the background, the standard curve
#'   with the statistics of the fit, the comparison of models, the excluded
#'   points and their effect on the calibration, the full quality assessment
#'   (with the wells of all standard levels against the plan when a level
#'   deviates from it), the results with the quality controls, the result
#'   summary and the warnings.
#'
#' In the exploration mode (`est_table` given) every table of results is
#' split in two, so that a page holds it: the sample result (`C`, under the
#' label of the Samples tab) and the exploratory values (`C.est`, under the
#' label of their tab), each with its label as a `caption` (italic, centred);
#' see [report_result_tables()]. An analysis of the samples without
#' exploratory values beyond the sample result says so in place of its
#' `C.est` table.
#'
#' With `criteria` (a custom type of analysis), the criteria applied follow
#' the legend, as a compact table under their group.
#'
#' With excluded points, the model and its parameters are those of the
#' calibration refitted without them, as accepted by the user; the detailed
#' report says so in a line.
#'
#' The head of the report has the date and the title; the
#' operator and the plate, when given, go to the page header (a `page_header`
#' block).
#'
#' In the tables, the range status (`RS`), the value source (`VS`) and the
#' inclusion (`Inc`) are written as compact codes (see [report_codes()]),
#' explained in the legend under the last table of results.
#'
#' @inheritParams save_report
#' @param type `"short"` or `"detailed"`.
#'
#' The parameters of a section (the background, the calibration) are a
#' `params` block: a label and a value on each line, written as a table
#' without lines so that the values are aligned under each other.
#'
#' @return A list of blocks, each a list with `type` (`page_header`, `date`,
#'   `title`, `heading`, `subheading`, `caption`, `params`, `line`, `strong`,
#'   `text`, `legend`, `metrics` (the statistics of the fit under the plot),
#'   `list`, `plot`, `table`, `page_break`) and its content; a `table` has
#'   an `align` (`"left"`, or `"center"` for the coefficients of the model)
#'   and may have `merge`, the columns whose equal cells are merged.
#' @param diagnostics The run diagnostics of the first page (see
#'   [report_run_diagnostics()]); required.
#' @keywords internal
report_blocks <- function(type = c('short', 'detailed'), date, title, method, scale = NULL, weights = NULL,
                          background = NULL, at_blank = NULL, equation = NULL,
                          model_table, result_table, means_table = NULL, qc_table = NULL,
                          exclusions = NULL, comparison = NULL, quality = NULL,
                          notes = character(0), lang = 'en', exclusion_effect = NULL,
                          operator = NULL, plate = NULL, exploration = NULL, units = NULL,
                          calibration_status = NULL, est_table = NULL, est_means_table = NULL,
                          est_dilution_table = NULL, curve_stats = NULL, criteria = NULL, diagnostics = NULL,
                          analyte = NULL, comments = NULL) {
    type <- match.arg(type)
    t <- function(key) tr(key, lang)
    b <- function(type, ...) list(type = type, ...)
    has_rows <- function(x) !is.null(x) && nrow(x) > 0
    # The columns of the coefficients (see get_coef_ci()) under their names
    if (has_rows(model_table)) {
        keys <- c(coef = 'report.coef_label', est = 'report.coef_estimate',
                  ci.lower = 'report.coef_ci_lower', ci.upper = 'report.coef_ci_upper')
        cols <- intersect(names(model_table), names(keys))
        names(model_table)[match(cols, names(model_table))] <- vapply(keys[cols], t, '')
    }
    table <- function(x, align = 'left', width = 0) {
        if (has_rows(x)) list(b('table', data = x, align = align, width = width))
    }
    line <- function(key, value) list(b('line', label = t(key), value = value))
    # The lines of a section as one block of parameters
    params <- function(...) {
        lines <- c(...)
        if (length(lines) > 0) {
            list(b('params', items = lapply(lines, function(l) list(label = l$label, value = l$value))))
        }
    }

    # The tables of results with compact codes; the legend explains the codes used
    exploring <- has_rows(est_table)
    coded <- lapply(list(result = result_table, qc = qc_table, means = means_table,
                         dilution = if (type == 'short') quality$tables$dilution,
                         est = est_table, est_means = if (exploring) est_means_table,
                         est_dilution = if (exploring) est_dilution_table),
                    report_codes, lang = lang)
    result_table <- coded$result$data
    qc_table <- coded$qc$data
    means_table <- coded$means$data
    dilution_table <- coded$dilution$data
    est_table <- coded$est$data
    est_means_table <- coded$est_means$data
    est_dilution_table <- coded$est_dilution$data
    legend_parts <- c(list(coded$result, coded$est), if (type == 'detailed') list(coded$qc),
                      list(coded$means, coded$est_means, coded$dilution, coded$est_dilution))
    legend_text <- report_legend(legend_parts, lang)
    legend <- if (nzchar(legend_text)) list(b('legend', text = legend_text))

    given <- function(x) length(x) == 1 && !is.na(x) && nzchar(trimws(x))
    page_header <- c(if (given(operator)) list(list(label = t('report.operator_label'), value = trimws(operator))),
                     if (given(plate)) list(list(label = t('report.plate_label'), value = trimws(plate))))
    head <- c(if (length(page_header) > 0) list(b('page_header', items = page_header)),
              list(b('date', text = format(as.Date(date), '%d.%m.%Y')),
                   b('title', text = if (is.null(title)) '' else title)))

    background_part <- if (!is.null(background) || !is.null(at_blank)) {
        c(list(b('heading', text = t('report.section_background'))),
          params(if (!is.null(background)) background_lines(background, lang, reasons = type == 'detailed'),
                 if (!is.null(at_blank)) line('report.at_blank', at_blank)))
    }
    # The exploratory values: the extrapolation, the non-detects, the LOD and their value (see exploration_lines())
    exploration_line <- if (length(exploration) > 0) exploration
    # The equation of the model, before its coefficients
    equation_line <- if (given(equation)) line('report.equation', equation)
    units_line <- if (given(units)) line('report.units', trimws(units))
    # A table of results and, in the exploration mode, its exploratory values, each under its label
    pair <- function(x, est, label, note = FALSE) {
        if (!exploring) return(table(x))
        c(list(label(t('summary.tab_final'))), table(x),
          list(label(t('summary.tab_estimates'))),
          if (note) list(b('text', text = t('report.estimates_note'))),
          if (has_rows(est)) table(est) else list(b('text', text = t('report.estimates_same'))))
    }
    shown <- function(x, est) has_rows(x) || (exploring && has_rows(est))
    caption <- function(text) b('caption', text = text)
    # The statistics of the fit, after the equation (see curve_stat_lines())
    stats_lines <- if (length(curve_stats) > 0) curve_stats
    # The criteria of a custom type of analysis, after the legend
    criteria_part <- if (!is.null(criteria)) {
        list(b('heading', text = paste0(t('crit.title'), ': ', t('crit.preset_custom'))),
             b('table', data = criteria_table(criteria, lang), align = 'left', merge = 1))
    }
    means_part <- if (shown(means_table, est_means_table)) {
        c(list(b('subheading', text = t('report.section_means'))), pair(means_table, est_means_table, caption))
    }

    # The first page, the same in both reports: the run diagnostics (the analyte first), the plot with the
    # statistics of the fit and, when there are a few, the levels of the quality controls
    if (is.null(diagnostics)) stop('The report needs the run diagnostics', call. = FALSE)
    excluded_keys <- if (has_rows(exclusions)) exclusions[[t('exclusion.key')]]
    qc_levels <- quality$tables$qc
    # A few QC levels fit on the first page; more go after the curve
    qc_on_first <- diagnostics$qc %in% c('passed', 'failed') && has_rows(qc_levels) && nrow(qc_levels) <= 4L
    plot_on_first <- !identical(calibration_status$status, 'background')
    analyte_row <- if (given(analyte)) {
        list(list(label = sub(':[[:space:]]*$', '', t('report.analyte_label')), value = trimws(analyte)))
    }
    rows <- c(analyte_row, report_diagnostic_rows(diagnostics, calibration_status, method, weights, units,
                                                  background, excluded_keys, lang))
    first_page <- c(
        list(b('params', items = rows, status = TRUE)),
        if (plot_on_first) {
            # Two nearly square panels across the page
            c(list(b('plot', height = 3.4)),
              if (length(diagnostics$curve_metrics)) {
                  metrics <- vapply(diagnostics$curve_metrics, function(x) paste0(x$label, x$value), '')
                  list(b('metrics', text = paste(metrics, collapse = '   \u00b7   ')))
              })
        },
        if (qc_on_first) {
            qc_first <- qc_levels
            bias <- match(t('col.bias'), names(qc_first))
            if (!is.na(bias)) names(qc_first)[bias] <- t('report.diagnostic_qc_bias')
            c(list(b('heading', text = t('report.diagnostic_qc_levels'), compact = TRUE)),
              table(qc_first, width = 1))
        },
        if (given(comments)) {
            lines <- trimws(strsplit(comments, '\r?\n')[[1]], which = 'right')
            c(list(b('heading', text = t('analysis.comments'), compact = TRUE)),
              lapply(lines[nzchar(lines)], function(x) b('text', text = x)))
        },
        list(b('page_break')))

    if (type == 'short') {
        # The first page has the fitting setup and the statistics of the fit; a lack-of-fit
        # shown there as a dash keeps its reason with the curve
        stat_details <- if (!plot_on_first || !length(diagnostics$curve_metrics)) stats_lines else
            if (isTRUE(diagnostics$lof_unavailable) && length(stats_lines) >= 3L) stats_lines[3L]
        return(c(head,
                 first_page,
                 list(b('heading', text = t('report.section_curve'))),
                 if (!plot_on_first) list(b('plot')),
                 params(equation_line, stat_details),
                 table(model_table, align = 'center'),
                 if (length(excluded_keys) > 0) {
                     list(c(line('report.excluded_wells', paste(excluded_keys, collapse = ', '))[[1]], space = TRUE))
                 },
                 # Only the levels that deviate from the plan, when there are any
                 if (has_rows(quality$tables$wells_deviating)) {
                     c(list(b('subheading', text = t('quality.section_wells'))), table(quality$tables$wells_deviating))
                 },
                 # The decision is on the first page; a rejected calibration says here which range is used
                 lapply(calibration_status$tail, function(x) b('text', text = x)),
                 if (!qc_on_first && has_rows(qc_levels)) {
                     c(list(b('heading', text = t('report.section_qc'))), table(qc_levels, width = 1))
                 },
                 list(b('heading', text = t('report.section_result'))),
                 params(if (!is.null(at_blank)) line('report.at_blank', at_blank), exploration_line),
                 pair(result_table, est_table, caption, note = TRUE),
                 # The result summary: the technical replicates and the agreement between dilutions
                 if (shown(means_table, est_means_table) || shown(dilution_table, est_dilution_table)) {
                     list(b('heading', text = t('report.section_summary')))
                 },
                 means_part,
                 if (shown(dilution_table, est_dilution_table)) {
                     c(list(b('subheading', text = t('summary.dilution_table'))),
                       pair(dilution_table, est_dilution_table, caption))
                 },
                 legend,
                 criteria_part))
    }

    parameters <- c(params(units_line,
                           line('report.method', method),
                           if (!is.null(scale)) line('report.scale', scale),
                           if (!is.null(weights)) line('report.weights', weights),
                           exploration_line),
                    if (has_rows(exclusions)) {
                        list(b('text', text = tr('report.refit_note', lang, n = nrow(exclusions))))
                    })

    quality_part <- NULL
    if (!is.null(quality)) {
        s <- quality$summary
        sub <- function(key, x) if (has_rows(x)) c(list(b('subheading', text = t(key))), table(x))
        quality_part <- c(list(b('heading', text = t('report.section_quality')),
                               b('strong', text = s$title)),
                          lapply(c(s$range, s$levels, s$reasons, s$warnings), function(x) b('text', text = x)),
                          sub('quality.section_standards', quality$tables$standards),
                          # All levels against the plan, when a level deviates from it
                          sub('quality.section_wells', quality$tables$wells),
                          sub('quality.section_curve', quality$tables$curve),
                          sub('quality.section_qc', quality$tables$qc),
                          sub('quality.section_samples', quality$tables$samples),
                          sub('quality.section_dilution', quality$tables$dilution),
                          sub('summary.dilution_detail', quality$tables$dilution_detail))
    }

    c(head,
      first_page,
      list(b('heading', text = t('report.section_parameters'))), parameters,
      background_part,
      list(b('heading', text = t('report.section_curve')), b('plot'),
           b('subheading', text = t('curve.coefs'))),
      params(equation_line, stats_lines),
      table(model_table, align = 'center'),
      if (has_rows(comparison)) {
          c(list(b('subheading', text = t('report.section_models'))), table(comparison),
            if (!is.null(attr(comparison, 'note'))) list(b('text', text = attr(comparison, 'note'))))
      },
      if (has_rows(exclusions)) c(list(b('subheading', text = t('report.section_exclusions'))), table(exclusions)),
      if (!is.null(exclusion_effect)) {
          c(list(b('subheading', text = t('effect.title'))),
            list(b('strong', text = t('effect.section_coefs'))), table(exclusion_effect$coefs),
            list(b('strong', text = t('effect.section_summary'))), table(exclusion_effect$summary),
            list(b('strong', text = t('effect.section_back_calc'))), table(exclusion_effect$back_calc))
      },
      quality_part,
      list(b('heading', text = t('report.section_result'))),
      pair(result_table, est_table, caption, note = TRUE),
      if (has_rows(qc_table)) c(list(b('subheading', text = t('report.section_qc'))), table(qc_table)),
      # The result summary; the agreement between dilutions of the sample result is in the quality of the run
      if (!is.null(means_part) || (exploring && has_rows(est_dilution_table))) {
          list(b('heading', text = t('report.section_summary')))
      },
      means_part,
      if (exploring && has_rows(est_dilution_table)) {
          c(list(b('subheading', text = t('summary.dilution_table')),
                 caption(t('summary.tab_estimates'))), table(est_dilution_table))
      },
      legend,
      criteria_part,
      if (length(notes) > 0) list(b('heading', text = t('report.section_warnings')), b('list', items = notes)))
}

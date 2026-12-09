#' Content of the Report
#'
#' The report is a list of blocks; the same blocks are written to Word
#' ([write_report()]) and shown as a preview in the app ([report_preview()]).
#'
#' * `short`: a first page with the run diagnostics (the status of the run,
#'   the background, the calibration, the model, the units, the quality
#'   controls and the samples with a result, see [report_run_diagnostics()]),
#'   the plot with the statistics of the fit and, when there are a few, the
#'   levels of the quality controls; then the standard curve (the equation and
#'   the coefficients, the standard wells excluded by the user, the standard
#'   levels that deviate from the plan of the wells when there are any), the
#'   quality controls when they did not fit on the first page, the sample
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
#' The head of the report has the date, the title and the analyte; the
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
#' @param diagnostics The run diagnostics of the first page of the short report
#'   (see [report_run_diagnostics()]); required for it.
#' @keywords internal
report_blocks <- function(type = c('short', 'detailed'), date, title, method, scale = NULL, weights = NULL,
                          background = NULL, at_blank = NULL, equation = NULL,
                          model_table, result_table, means_table = NULL, qc_table = NULL,
                          exclusions = NULL, comparison = NULL, quality = NULL,
                          notes = character(0), lang = 'en', exclusion_effect = NULL,
                          operator = NULL, plate = NULL, exploration = NULL, units = NULL,
                          calibration_status = NULL, est_table = NULL, est_means_table = NULL,
                          est_dilution_table = NULL, curve_stats = NULL, criteria = NULL, diagnostics = NULL,
                          analyte = NULL) {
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
                   b('title', text = if (is.null(title)) '' else title)),
              if (given(analyte)) list(b('line', label = t('report.analyte_label'), value = trimws(analyte),
                                         space = TRUE)))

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

    if (type == 'short') {
        if (is.null(diagnostics)) stop('The short report needs the run diagnostics', call. = FALSE)
        excluded_keys <- if (has_rows(exclusions)) exclusions[[t('exclusion.key')]]
        qc_levels <- quality$tables$qc
        # A few QC levels fit on the first page; more go after the curve
        qc_on_first <- diagnostics$qc %in% c('passed', 'failed') && has_rows(qc_levels) && nrow(qc_levels) <= 4L
        plot_on_first <- !identical(calibration_status$status, 'background')
        # The first page has the fitting setup and the statistics of the fit; a lack-of-fit
        # shown there as a dash keeps its reason with the curve
        stat_details <- if (!plot_on_first || !length(diagnostics$curve_metrics)) stats_lines else
            if (isTRUE(diagnostics$lof_unavailable) && length(stats_lines) >= 3L) stats_lines[3L]
        rows <- report_diagnostic_rows(diagnostics, calibration_status, method, weights, units,
                                       background, excluded_keys, lang)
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
                bias <- match(t('col.bias'), names(qc_levels))
                if (!is.na(bias)) names(qc_levels)[bias] <- t('report.diagnostic_qc_bias')
                c(list(b('heading', text = t('report.diagnostic_qc_levels'), compact = TRUE)),
                  table(qc_levels, width = 1))
            },
            list(b('page_break')))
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


#' Aligned Summary Rows for the Diagnostic Page
#' @keywords internal
report_diagnostic_rows <- function(d, cal, method, weights, units, bg, excluded, lang) {
    t <- function(key, ...) tr(paste0('report.diagnostic_', key), lang, ...)
    row <- function(label, value, status = NULL) {
        list(list(label = sub(':[[:space:]]*$', '', label), value = value,
                  status = status, status_text = if (length(status)) t(status)))
    }
    join <- function(...) paste(Filter(function(x) length(x) > 0L && nzchar(x), list(...)), collapse = ' · ')

    run <- t(d$run)
    if (d$run == 'failed') run <- join(run, t('review_only'))
    if (d$profile %in% setdiff(analysis_types(), 'none')) {
        run <- join(run, tr(paste0('crit.preset_', d$profile), lang))
    }

    background <- if (is.null(bg)) t('background_missing') else if (identical(bg$status, 'ok')) {
        avg <- sprintf('%.4f OD', bg$value)
        if (is.finite(bg$sd)) avg <- sprintf('%.4f OD (SD %.4f)', bg$value, bg$sd)
        join(t('background_subtracted', value = avg),
             paste0(paste(role_labels(bg$roles, lang), collapse = ' + '), ' (',
                    t('background_wells', n = bg$n, total = bg$n_roles), ')'))
    } else if (identical(bg$status, 'unavailable')) {
        t('background_unavailable', total = bg$n_roles)
    } else {
        t('background_not_subtracted')
    }

    counts <- d$calibration
    cal_status <- if (!is.null(cal) && !is.null(counts) && !identical(cal$status, 'background')) {
        if (isFALSE(counts$accepted)) 'failed' else 'passed'
    }
    calibration <- if (is.null(cal)) t('not_assessed') else if (identical(cal$status, 'background')) {
        t('not_assessed')
    } else if (is.null(counts)) {
        join(cal$title, sub('[.]$', '', paste(cal$head, collapse = ' ')))
    } else {
        levels <- t('cal_levels', n = counts$n_pass, total = counts$n_levels)
        if (isFALSE(counts$accepted)) {
            reasons <- if (length(d$calibration_failures)) {
                paste(vapply(names(d$calibration_failures), function(k) {
                    paste0(t(paste0('cal_', k)), ': ', d$calibration_failures[[k]])
                }, ''), collapse = '; ')
            }
            join(t('failed'), paste0(levels, ' (', t('minimum', n = counts$n_needed), ')'), reasons)
        } else {
            accepted_range <- if (length(d$range) == 2L && all(is.finite(d$range))) {
                paste0(paste(signif(d$range, 3), collapse = '–'),
                       if (length(units) == 1L && !is.na(units) && nzchar(trimws(units))) paste0(' ', trimws(units)))
            }
            join(t('passed'), levels, accepted_range,
                 if (identical(cal$status, 'no_cv')) t('cal_cv_unassessed', n = counts$n_no_cv))
        }
    }
    if (length(excluded) > 0L) calibration <- join(calibration, t('cal_wells_excluded', n = length(excluded)))

    qc <- t(d$qc)
    if (d$qc %in% c('passed', 'failed')) {
        qc <- join(qc, t('qc_counts', n = d$qc_pass, total = d$qc_total))
    }
    if (length(d$qc_failure) > 0L) {
        limit <- function(p, n) ceiling((p - 1e-9) * n)
        q <- d$qc_failure
        if (nrow(q$levels) > 0L) {
            # Show up to three offenders; the full table remains available later if needed.
            levels <- utils::head(q$levels, 3L)
            needed <- limit(q$level_fraction, levels$n)
            labels <- if (length(needed) == nrow(levels)) {
                sprintf('%s %s/%s (%s)', levels$id, levels$n.pass, levels$n,
                        vapply(needed, function(n) t('minimum', n = n), ''))
            } else sprintf('%s %s/%s', levels$id, levels$n.pass, levels$n)
            if (nrow(q$levels) > 3L) labels <- c(labels, t('more_levels', n = nrow(q$levels) - 3L))
            qc <- join(qc, paste(labels, collapse = '; '))
        }
        target <- limit(q$fraction, d$qc_total)
        if (length(target) == 1L && d$qc_pass < target) qc <- join(qc, t('minimum_overall', n = target))
    }

    sm <- d$samples
    samples <- if (!is.null(sm$qualified)) {
        reasons <- if (length(sm$reasons)) {
            paste(vapply(names(sm$reasons), function(k) {
                paste0(t(paste0('sample_', k)), ': ', sm$reasons[[k]])
            }, ''), collapse = '; ')
        }
        join(paste0(sm$qualified, '/', sm$total), reasons)
    } else if (!is.null(sm$total) && sm$total > 0L) {
        t('samples_withheld', total = sm$total)
    } else {
        t('no_samples')
    }
    unit <- if (length(units) == 1L && !is.na(units) && nzchar(trimws(units))) trimws(units)
        else t('units_missing')
    c(row(t('run'), run, d$run),
      row(tr('report.section_background', lang), background),
      row(t('calibration_row'), calibration, cal_status),
      row(t('model_weighting'), join(method, if (length(weights)) weights else t('unweighted'),
                                    if (length(d$residual_scale)) t('residual_scale', scale = d$residual_scale))),
      row(t('units_row'), unit),
      row(t('qc'), qc, d$qc),
      row(t('samples'), samples))
}


#' Status and QC Counts for the Diagnostic Page
#'
#' The status of the run is the decision of [assess_run()]: a run without
#' quality controls in its design is accepted on its calibration. The quality
#' controls are `"not_planned"` without QC wells in the data, `"not_assessed"`
#' when they were planned but the background or the calibration gives no basis
#' for them, else `"passed"` or `"failed"`.
#'
#' @param result Output of [calculate()].
#' @param profile Type of analysis (see [analysis_types()]).
#' @param assessment The assessment of the samples of the result summary (see
#'   [assess_samples()]).
#' @param lang Language code.
#'
#' @return A list for [report_diagnostic_rows()].
#' @keywords internal
report_run_diagnostics <- function(result, profile = 'none', assessment = result$quality, lang = 'en') {
    q <- result$quality
    qc <- q$qc
    measurable <- !identical(q$background, 'unavailable')
    calibration_ok <- !isFALSE(q$calibration$accepted)
    qc_planned <- !is.null(qc)
    qc_assessed <- qc_planned && measurable && calibration_ok && !is.null(qc$accepted) && !is.na(qc$accepted)
    run <- if (!measurable) 'not_assessed' else if (isTRUE(q$accepted)) 'passed' else 'failed'
    list(profile = if (length(profile) == 1L && !is.na(profile)) profile else 'none',
         run = run,
         qc = if (!qc_planned) 'not_planned' else if (!qc_assessed) 'not_assessed' else
             if (isTRUE(qc$accepted)) 'passed' else 'failed',
         calibration = q$calibration,
         range = result$calibration_range,
         calibration_failures = if (measurable && !calibration_ok) report_calibration_failures(q$standards),
         qc_pass = if (qc_assessed) sum(qc$wells$pass, na.rm = TRUE),
         qc_total = if (qc_assessed) nrow(qc$wells),
         qc_failure = if (qc_assessed && isFALSE(qc$accepted)) {
             list(levels = if (is.null(qc$levels)) data.frame()
                  else qc$levels[which(!qc$levels$pass), , drop = FALSE],
                  level_fraction = q$criteria$qc_level_fraction, fraction = q$criteria$qc_fraction)
         },
         residual_scale = if (!is.null(result$fit)) {
             if (isTRUE(result$fit$log_scale)) 'log₁₀(OD)' else 'OD'
         },
         curve_metrics = if (inherits(result$fit, 'lin_fit')) curve_stat_lines(result, lang, compact = TRUE),
         lof_unavailable = length(result$lack_of_fit$p) != 1L || is.na(result$lack_of_fit$p),
         samples = report_sample_counts(result$result, assessment, run))
}


#' Count Causes on Rejected Calibration Levels
#' @keywords internal
report_calibration_failures <- function(standards) {
    if (is.null(standards)) return(NULL)
    bad <- standards[which(!standards$pass), , drop = FALSE]
    metric <- bad$status == 'fail'
    bias <- !within_limit(bad$bias, bad$bias.limit) & !is.na(bad$bias)
    cv <- !within_limit(bad$calc.cv, bad$cv.limit) & !is.na(bad$calc.cv)
    reasons <- c(bias = sum(metric & bias), precision = sum(metric & cv),
                 range = sum(bad$status == 'outside_interval'),
                 wells = sum(!metric & bad$status != 'outside_interval'))
    reasons[reasons > 0]
}


#' Count Original Samples with a Result for the Diagnostic Page
#'
#' A sample (the identity of the agreement between dilutions) counts once
#' when one of its technical replicate sets has a mean within the range, its
#' replicate precision is not above the limit and its dilutions do not
#' disagree: the sets and the dilutions of the result summary (see
#' [assess_samples()]), so that the count follows its rules (a single
#' replicate counts unless it is withheld). Exploratory values do not count.
#' The other samples get one reason each, as the warnings of the summary:
#' the dilutions disagree, the precision is above the limit, one replicate
#' only was usable, or no value lies within the range.
#'
#' @param wells Well-level sample results.
#' @param assessment Output of [assess_samples()].
#' @param run Status of the run (see [report_run_diagnostics()]): only an
#'   accepted run reports its samples.
#'
#' @return A list with `total` (samples), `qualified` (`NULL` when the run is
#'   not accepted) and `reasons` (a named count).
#' @keywords internal
report_sample_counts <- function(wells, assessment, run) {
    if (is.null(wells) || nrow(wells) == 0L) return(list(total = 0L, qualified = NULL))
    cols <- sample_key_columns(wells)
    if (length(cols) == 0L) return(list(total = NULL, qualified = NULL))
    keys <- unique(row_keys(wells, cols))
    out <- list(total = length(keys), qualified = NULL)
    if (!identical(run, 'passed') || is.null(assessment$sets)) return(out)

    sets <- assessment$sets
    per_set <- row_keys(sets, cols)
    high_cv <- sets$cv.status %in% 'high_cv'
    eligible <- per_set[is.finite(sets$mean) & !high_cv]
    dil <- assessment$dilution
    failed <- if (!is.null(dil)) row_keys(dil[which(!dil$pass), , drop = FALSE], cols)
    qualified <- setdiff(intersect(keys, eligible), failed)
    out$qualified <- length(qualified)
    lost <- setdiff(keys, qualified)
    if (length(lost)) {
        single <- per_set[sets$n >= 2 & sets$n.quantified == 1 & !is.finite(sets$mean)]
        reasons <- vapply(lost, function(k) {
            if (k %in% failed) 'dilutions' else if (k %in% per_set[high_cv]) 'precision' else
                if (k %in% single) 'single' else 'no_value'
        }, '')
        out$reasons <- table(factor(reasons, levels = c('no_value', 'single', 'precision', 'dilutions')))
        out$reasons <- out$reasons[out$reasons > 0L]
    }
    out
}


#' Tables of the Wells in the Report
#'
#' Without the exploration mode the wells give one table. In it (a column
#' `conc.est`) they give two, which a page holds: the sample result (the
#' measurement, `C` and the inclusion) and the exploratory values (`C.est`,
#' its interval and the value source); both keep the identification of the
#' wells, the dilution and the range status.
#'
#' @param wells Well-level results with the column names of [calculate()].
#'
#' @return A list with `result` and `estimates` (`NULL` without the
#'   exploration mode), their columns in display order (see
#'   [result_columns()]).
#' @keywords internal
report_result_tables <- function(wells) {
    if (is.null(wells)) return(list(result = NULL, estimates = NULL))
    columns <- result_columns(names(wells))
    if (!'conc.est' %in% columns) return(list(result = wells[, columns, drop = FALSE], estimates = NULL))
    estimates_only <- c('conc.est', 'conc.lower', 'conc.upper', 'value.source')
    result_only <- c('OD', 'OD.corrected', 'conc', 'included')
    list(result = wells[, setdiff(columns, estimates_only), drop = FALSE],
         estimates = wells[, setdiff(columns, result_only), drop = FALSE])
}


#' Background in the Report
#'
#' The roles subtracted, the wells used, their mean OD and SD, and the wells
#' excluded by the user from these roles.
#'
#' @param bg The `background` element of [calculate()] (see
#'   [background_summary()]).
#' @param lang Language code.
#' @param reasons Whether the excluded wells are listed with their reasons.
#'
#' @return A list of `line` blocks.
#' @keywords internal
background_lines <- function(bg, lang = 'en', reasons = FALSE) {
    line <- function(key, value) list(type = 'line', label = tr(key, lang), value = value)
    if (length(bg$roles) == 0) return(list(line('report.bg_type', tr('bg.none_subtracted', lang))))
    num <- function(x) if (is.na(x)) '\u2014' else sprintf('%.4f', x)
    excluded <- bg$wells[bg$wells$excluded & bg$wells$role %in% bg$roles, , drop = FALSE]
    c(list(line('report.bg_type', paste(role_labels(bg$roles, lang), collapse = ' + ')),
           line('report.bg_used', paste0(bg$n, '/', bg$n_roles)),
           line('report.bg_mean', if (isTRUE(bg$empty)) tr('bg.unavailable', lang) else {
               paste0(num(bg$mean), ' (\u00b1', num(bg$sd), ')')
           })),
      if (nrow(excluded) > 0) {
          list(line('report.excluded_wells', if (reasons) excluded_text(bg) else paste(excluded$key, collapse = ', ')))
      })
}


#' Compact Codes of the Report Tables
#'
#' The range status (`RS`), the value source (`VS`) and the inclusion
#' (`Inc`) of the tables of results, shortened for the width of a page; in
#' the precision of the replicates and the verdict on the dilutions, "No
#' result" becomes a dash with the range status of the wells in RS codes
#' (`"\u2013 (NS; A)"`) and "Not assessable" `"n/a"`. The codes are the same
#' in every language; the legend explains them.
#'
#' @param table A table of results with the short column names (see
#'   [abbreviate_columns()]) and the translated values (see
#'   [localize_result()]), or `NULL`.
#' @param lang Language code.
#'
#' @return `report_code_map()`: for each column, a named character vector:
#'   the code of each key. `report_codes()`: a list with `data` (the table
#'   with the codes) and `used` (for each column, the keys of the codes in
#'   the table) and `columns` (the column names of the table).
#' @keywords internal
report_code_map <- function() {
    list(RS = c(ok = 'OK', above = 'A', below = 'B', missing = 'M', no_solution = 'NS', od_le_nc = 'BL',
                excluded = 'X', no_background = 'NB', no_range = 'NR', high_cv = 'HCV', nonlinear = 'DNL'),
         VS = c(Interp = 'I', Extrap = 'E', Subst = 'S', None = '\u2013'),
         Inc = c(inc_yes = 'Y', inc_no = 'N'),
         status = c(no_result = '\u2013', not_assessable = 'n/a'))
}

#' @rdname report_code_map
report_codes <- function(table, lang = 'en') {
    if (is.null(table)) return(list(data = NULL, used = list(), columns = character(0)))
    map <- report_code_map()
    labels <- list(RS = vapply(names(map$RS), function(k) tr(paste0('flag.', k), lang), ''),
                   VS = stats::setNames(names(map$VS), names(map$VS)),
                   Inc = vapply(names(map$Inc), function(k) tr(paste0('value.', k), lang), ''))
    used <- list()
    # The precision of the replicates and the verdict on the dilutions
    no_result <- tr('summary.no_result', lang)
    not_assessable <- tr('value.not_assessable', lang)
    rs_keys <- stats::setNames(names(labels$RS), labels$RS)
    for (col in intersect(c(tr('col.precision', lang), tr('col.pass', lang)), names(table))) {
        table[[col]] <- vapply(as.character(table[[col]]), function(v) {
            if (is.na(v)) return(NA_character_)
            if (v == not_assessable) {
                used$status <<- unique(c(used$status, 'not_assessable'))
                return(map$status[['not_assessable']])
            }
            if (!startsWith(v, no_result)) return(v)
            used$status <<- unique(c(used$status, 'no_result'))
            reason <- sub('^[(](.*)[)]$', '\\1', trimws(substring(v, nchar(no_result) + 1)))
            if (!nzchar(reason)) return(map$status[['no_result']])
            parts <- strsplit(reason, '; ', fixed = TRUE)[[1]]
            k <- rs_keys[parts]
            used$RS <<- unique(c(used$RS, k[!is.na(k)]))
            paste0(map$status[['no_result']], ' (', paste(ifelse(is.na(k), parts, map$RS[k]), collapse = '; '), ')')
        }, '', USE.NAMES = FALSE)
    }
    for (col in intersect(setdiff(names(map), 'status'), names(table))) {
        keys <- stats::setNames(names(labels[[col]]), labels[[col]])
        values <- as.character(table[[col]])
        table[[col]] <- vapply(values, function(v) {
            if (is.na(v)) return(NA_character_)
            parts <- strsplit(v, '; ', fixed = TRUE)[[1]]
            k <- keys[parts]
            used[[col]] <<- unique(c(used[[col]], k[!is.na(k)]))
            paste(ifelse(is.na(k), parts, map[[col]][k]), collapse = '; ')
        }, '', USE.NAMES = FALSE)
    }
    list(data = table, used = used, columns = names(table))
}


#' Legend of the Report Tables
#'
#' The short column names of the tables (see [abbreviations_table()]); the
#' columns with compact codes list the codes used, in their order in
#' [report_code_map()].
#'
#' @param parts Outputs of [report_codes()] of the tables under the legend.
#' @param lang Language code.
#'
#' @return One string, empty for none.
#' @keywords internal
report_legend <- function(parts, lang = 'en') {
    columns <- unique(unlist(lapply(parts, `[[`, 'columns')))
    legend <- abbreviations_table(columns, lang)
    if (is.null(legend)) legend <- data.frame(character(0), character(0))
    map <- report_code_map()
    meaning <- function(col, key) {
        switch(col, RS = tr(paste0('flag.', key), lang), VS = tr(paste0('abbr.vs_', tolower(key)), lang),
               Inc = tr(paste0('value.', key), lang))
    }
    terms <- legend[[2]]
    for (col in intersect(c('RS', 'VS', 'Inc'), legend[[1]])) {
        i <- match(col, legend[[1]])
        if (col == 'VS') terms[i] <- tr('abbr.term_VS_report', lang)
        used <- unique(unlist(lapply(parts, function(p) p$used[[col]])))
        keys <- setdiff(names(map[[col]])[names(map[[col]]) %in% used], 'ok')
        if (length(keys) > 0) {
            # The dash of "no estimate" is quoted, not to be read as the separator
            shown <- ifelse(map[[col]][keys] == '\u2013', tr('abbr.code_dash', lang), map[[col]][keys])
            codes <- paste(shown, vapply(keys, function(k) meaning(col, k), ''), sep = ' \u2013 ')
            terms[i] <- paste0(terms[i], ' (', paste(codes, collapse = ', '), ')')
        }
    }
    status <- unique(unlist(lapply(parts, function(p) p$used$status)))
    status <- names(map$status)[names(map$status) %in% status]
    terms <- c(paste(legend[[1]], terms, sep = ' \u2013 '),
               vapply(status, function(k) tr(paste0('abbr.code_', k), lang), '', USE.NAMES = FALSE))
    paste0(tr('abbr.title', lang), ': ', paste(terms, collapse = '; '), '.')
}


#' Numbers of a Report Table as Text
#'
#' Each value with its own digits, without the trailing zeros that a common
#' format of the column would add (1540 rather than 1540.0); `NA` is empty.
#'
#' @param data A data.frame.
#'
#' @return The data.frame with character columns.
#' @keywords internal
report_table_text <- function(data) {
    data[] <- lapply(data, function(x) {
        if (is.numeric(x)) {
            vapply(x, function(v) {
                if (is.na(v)) '' else format(v, digits = 15, scientific = FALSE, drop0trailing = TRUE, trim = TRUE)
            }, '')
        } else {
            x <- as.character(x)
            ifelse(is.na(x), '', x)
        }
    })
    data
}


#' A Report Table for Word
#'
#' Aptos Narrow; the header in bold; thin lines above and under the header
#' and under the last row; alternate rows of values on a light grey
#' background; numbers aligned to the right. The header is repeated on each
#' page, and a row is not split between pages. With `merge`, the equal
#' cells of these columns are merged and each group is closed by a line,
#' without the shading.
#'
#' @param data A data.frame.
#' @param merge Indices of the columns whose equal cells are merged, or
#'   `NULL`.
#'
#' @param width Preferred fraction of the text width; zero uses the default.
#' @param font Font family of the table (the PDF report uses one installed,
#'   see [pdf_fonts()]).
#' @return A flextable.
#' @keywords internal
report_flextable <- function(data, merge = NULL, width = 0, font = 'Aptos Narrow') {
    # Numbers, also those given as text (the tables of the samples are formatted before), to the right
    numbers <- which(vapply(data, function(x) {
        if (is.numeric(x)) return(TRUE)
        x <- trimws(as.character(x))
        x <- x[!is.na(x) & nzchar(x)]
        length(x) > 0 && !anyNA(suppressWarnings(as.numeric(x)))
    }, TRUE))
    data <- report_table_text(data)
    thin <- officer::fp_border(width = 0.5, color = 'black')
    ft <- flextable::flextable(data)
    ft <- flextable::border_remove(ft)
    ft <- flextable::font(ft, fontname = font, part = 'all')
    ft <- flextable::fontsize(ft, size = 10, part = 'all')
    ft <- flextable::bold(ft, bold = FALSE, part = 'body')
    ft <- flextable::bold(ft, bold = TRUE, part = 'header')
    ft <- flextable::align(ft, align = 'left', part = 'all')
    if (length(numbers) > 0) ft <- flextable::align(ft, j = numbers, align = 'right', part = 'all')
    ft <- flextable::padding(ft, padding.top = 1, padding.bottom = 1, padding.left = 3, padding.right = 3,
                             part = 'all')
    ft <- flextable::hline_top(ft, border = thin, part = 'header')
    ft <- flextable::hline_bottom(ft, border = thin, part = 'header')
    ft <- flextable::hline_bottom(ft, border = thin, part = 'body')
    if (length(merge) > 0) {
        # Equal cells merged, each group closed by a line instead of the shading of every other row
        ft <- flextable::merge_v(ft, j = merge)
        ft <- flextable::valign(ft, j = merge, valign = 'top', part = 'body')
        ends <- which(c(data[[merge[1]]][-1] != data[[merge[1]]][-nrow(data)], FALSE))
        if (length(ends) > 0) {
            ft <- flextable::hline(ft, i = ends, border = officer::fp_border(width = 0.25, color = 'grey50'))
        }
    } else if (nrow(data) > 1) {
        ft <- flextable::bg(ft, i = seq(2, nrow(data), by = 2), bg = '#F2F2F2', part = 'body')
    }
    # A row is not split between two pages
    flextable::set_table_properties(ft, layout = 'autofit', width = width, opts_word = list(split = FALSE))
}


#' Split a Diagnostic Value into the Status Word and Its Explanation
#' @keywords internal
report_status_parts <- function(item) {
    colors <- c(passed = '#146C43', failed = '#B42318')
    if (length(item$status) != 1L || !item$status %in% names(colors) ||
        length(item$status_text) != 1L || !startsWith(item$value, item$status_text)) return(NULL)
    list(label = item$status_text, rest = substring(item$value, nchar(item$status_text) + 1L),
         color = unname(colors[item$status]))
}


#' Parameters of a Report Section for Word
#'
#' The labels in one column and the values, in bold, in the other: a table
#' without lines, so that the values are aligned under each other and a
#' long value wraps within its column.
#'
#' With `status` (the run diagnostics of the short report) the labels are in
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
    for (block in blocks) {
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
            text = officer::body_add_fpar(report, officer::fpar(officer::ftext(block$text, norm_text), fp_p = plain)),
            legend = officer::body_add_fpar(report, officer::fpar(officer::ftext(block$text, small_text),
                                                                  fp_p = officer::fp_par(padding.top = 6))),
            # The statistics of the fit, centred under the plot and a little larger than the text
            metrics = officer::body_add_fpar(report, officer::fpar(officer::ftext(block$text, font(11.5)),
                                                                   fp_p = officer::fp_par(text.align = 'center',
                                                                                          padding.top = 4))),
            list = Reduce(function(r, item) {
                officer::body_add_fpar(r, officer::fpar(officer::ftext(paste('-', item), norm_text), fp_p = plain))
            }, block$items, report),
            page_break = officer::body_add_break(report),
            plot = officer::body_add_gg(report, plot, width = 7,
                                       height = if (is.null(block$height)) 3.2 else block$height),
            params = flextable::body_add_flextable(report, report_params_flextable(block$items, block$status), align = 'left'),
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
                           value <- if (is.null(status)) item$value else {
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
#' @param diagnostics The run diagnostics of the short report (see
#'   `report_run_diagnostics()`); required for it.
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
                        analyte = NULL) {
    blocks <- report_blocks(type, date = date, title = title, method = method, scale = scale, weights = weights,
                            background = background, at_blank = at_blank, equation = equation,
                            model_table = model_table, result_table = result_table, means_table = means_table,
                            qc_table = qc_table, exclusions = exclusions, comparison = comparison,
                            quality = quality, notes = notes, lang = lang, exclusion_effect = exclusion_effect,
                            operator = operator, plate = plate, exploration = exploration, units = units,
                            calibration_status = calibration_status, est_table = est_table,
                            est_means_table = est_means_table, est_dilution_table = est_dilution_table,
                            curve_stats = curve_stats, criteria = criteria, diagnostics = diagnostics,
                            analyte = analyte)
    write_report(blocks, file, plot)
}

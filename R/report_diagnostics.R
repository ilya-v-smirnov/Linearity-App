# Diagnostic page of the report: aligned summary rows, status and QC counts, causes on rejected calibration
# levels, counts of samples with a result.
# Key: report_diagnostic_rows(), report_run_diagnostics(), report_calibration_failures(), report_sample_counts().
# Called by report_blocks() (report.R).

#' Aligned Summary Rows for the Diagnostic Page
#' @keywords internal
report_diagnostic_rows <- function(d, cal, method, weights, units, bg, excluded, lang) {
    t <- function(key, ...) tr(paste0('report.diagnostic_', key), lang, ...)
    row <- function(label, value, status = NULL) {
        list(list(label = sub(':[[:space:]]*$', '', label), value = value,
                  status = status, status_text = if (length(status)) t(status)))
    }
    join <- function(...) paste(Filter(function(x) length(x) > 0L && nzchar(x), list(...)), collapse = ' \u00b7 ')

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
                paste0(paste(signif(d$range, 3), collapse = '\u2013'),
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
            } else {
                sprintf('%s %s/%s', levels$id, levels$n.pass, levels$n)
            }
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
             if (isTRUE(result$fit$log_scale)) 'log\u2081\u2080(OD)' else 'OD'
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

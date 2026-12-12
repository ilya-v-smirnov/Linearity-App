# Quality tables and acceptance criteria UI: HTML/limit formatting, quality tables and summaries, standard
# points table, criteria editor/viewer modules.
# Key: quality_tables(), quality_summary(), standard_points_table(), mod_criteria_server() -> criteria, type.

#' Escape Text for HTML
#'
#' @param x Character vector.
#'
#' @return `x` with `&`, `<`, `>` and quotes replaced by HTML entities.
#' @keywords internal
html_escape <- function(x) {
    x <- gsub('&', '&amp;', x, fixed = TRUE)
    x <- gsub('<', '&lt;', x, fixed = TRUE)
    x <- gsub('>', '&gt;', x, fixed = TRUE)
    x <- gsub('"', '&quot;', x, fixed = TRUE)
    gsub("'", '&#39;', x, fixed = TRUE)
}


#' Decimals That Tell a Value From Its Limit
#'
#' A value shown next to a verdict must lie on the side of the limit that the
#' verdict says: a bias of 20.04 % fails a limit of 20 %, but shown with one
#' decimal it reads 20.0. One decimal is used by default; where the value so
#' rounded equals a threshold (`center - limit` or `center + limit`) while the
#' value itself does not, more decimals are used, up to `max_digits`, until
#' the shown value differs from the threshold.
#'
#' @param x Values.
#' @param limit Allowed deviation from `center` (recycled).
#' @param center Centre of the allowed interval (recycled): 0 for a bias or a
#'   CV, 100 for a recovery.
#' @param digits,max_digits Default and largest number of decimals.
#'
#' @return Integer vector of decimals, one per value.
#' @keywords internal
limit_digits <- function(x, limit, center = 0, digits = 1L, max_digits = 4L) {
    n <- length(x)
    out <- rep(as.integer(digits), n)
    if (n == 0 || length(limit) == 0) return(out)
    limit <- rep_len(limit, n)
    center <- rep_len(center, n)
    on_threshold <- function(i, d) {
        th <- center[i] + c(-1, 1) * limit[i]
        # Equal to the threshold within the tolerance of the criteria (see within_limit()): shown as equal
        any(abs(round(x[i], d) - th) < 1e-9 * max(1, abs(th))) &&
            !any(abs(x[i] - th) <= limit_tolerance(limit[i]))
    }
    for (i in which(!is.na(x) & !is.na(limit) & !is.na(center))) {
        while (out[i] < max_digits && on_threshold(i, out[i])) out[i] <- out[i] + 1L
    }
    out
}


#' Format Percentages Against Their Limit
#'
#' @inheritParams limit_digits
#'
#' @return Character vector: the values with the decimals of [limit_digits()]
#'   (one by default), `""` for `NA`.
#' @keywords internal
pct_limit <- function(x, limit, center = 0) {
    ifelse(is.na(x), '', sprintf('%.*f', limit_digits(x, limit, center), x))
}


#' Quality Tables for Display
#'
#' Formats the parts of a quality assessment (see [assess_run()]) as tables
#' with translated column names, for the app and the report.
#'
#' @param quality The `quality` element of [calculate()], or a list with the
#'   same elements (e.g. `samples`, `sets`, `dilution` and `dilution_na` from
#'   [assess_samples()] or [assess_estimates()]); without `sets` the
#'   dilutions measured are read from `samples`.
#' @param lang Language code.
#' @param highlight If `TRUE`, the values failing the acceptance criteria are
#'   wrapped in `<span class="crit-fail">` and the texts from the data are
#'   escaped, for tables rendered as HTML: the bias, CV and verdict of the
#'   standards, the CV and precision of the technical replicates, the
#'   deviation from the mean, the CV between dilutions and the verdict of the
#'   dilutions (limits from `quality$criteria`, by default those of
#'   [qc_criteria()]).
#' @param rounding Rounding of the concentrations of the samples and the
#'   dilutions: a list with `fun` and `par` (see [mod_rounding_server()]);
#'   `NULL` for three significant digits.
#' @param hide Identification columns left out of the tables of the samples
#'   and the dilutions (see [hideable_columns()]); the samples are still
#'   told apart by them.
#'
#' @return A named list of data.frames (`standards`, `wells`,
#'   `wells_deviating`, `qc`, `samples`, `dilution`, `dilution_detail`,
#'   `curve`); absent parts are `NULL`. `dilution` has one row per sample (the
#'   dilutions measured, as a range with their number, and the number
#'   compared, the mean over them, the CV between them and the verdict with
#'   the criterion failed) and `dilution_detail` one row per
#'   sample and dilution (the mean of the replicates, the mean over the
#'   dilutions and the deviation from it). The standards are sorted by decreasing concentration.
#'   `wells` has the wells of every standard level against the plan (planned,
#'   fitted, back-calculated and the lost wells with their reasons) and
#'   `wells_deviating` only its levels with fewer back-calculated wells than
#'   planned; both are `NULL` when no level deviates from the plan.
#' @export
quality_tables <- function(quality, lang = 'en', highlight = FALSE, rounding = NULL, hide = NULL) {
    t <- function(key) tr(key, lang)
    num <- function(x, digits = 3) ifelse(is.na(x), '', as.character(signif(x, digits)))
    conc <- function(x) {
        if (is.null(rounding)) return(num(x))
        ifelse(is.na(x), '', as.character(rounding$fun(x, rounding$par)))
    }
    pct <- function(x) ifelse(is.na(x), '', sprintf('%.1f', x))
    mark <- function(x) ifelse(x, t('quality.pass'), t('quality.fail'))
    name <- function(df, keys) stats::setNames(df, vapply(keys, t, ''))
    # Identification columns keep their order; known ones are translated
    id_keys <- function(cols) {
        known <- c(id = 'col.id', sample.name = 'col.sample', dilution = 'col.df', sample.date = 'col.date')
        ifelse(cols %in% names(known), known[cols], cols)
    }
    # Identification columns empty in every row (e.g. no dates) are left out
    filled <- function(cols, ...) {
        tables <- Filter(Negate(is.null), list(...))
        cols[vapply(cols, function(col) {
            any(vapply(tables, function(x) any(!is.na(x[[col]]) & nzchar(as.character(x[[col]]))), logical(1)))
        }, logical(1))]
    }
    # Tables rendered as HTML: the texts from the data are escaped
    as_text <- function(df) {
        df[] <- lapply(df, function(x) {
            x <- ifelse(is.na(x), '', as.character(x))
            if (highlight) html_escape(x) else x
        })
        df
    }
    # Values failing the criteria are wrapped in a span for display as HTML
    fail <- function(x, failed) {
        if (highlight) ifelse(!is.na(failed) & failed, paste0('<span class="crit-fail">', x, '</span>'), x) else x
    }
    criteria <- if (is.null(quality$criteria)) qc_criteria() else quality$criteria

    standards <- NULL
    wells <- NULL
    wells_deviating <- NULL
    st <- quality$standards
    if (!is.null(st)) {
        st <- st[order(st$conc, decreasing = TRUE), , drop = FALSE]
        # Values that cannot be computed (no points, one point for the CV) as dashes
        dash <- function(x) ifelse(x == '', '\u2014', x)
        bias_failed <- !within_limit(st$bias, st$bias.limit)
        cv_failed <- exceeds_limit(st$calc.cv, st$cv.limit)
        # A level planned in replicate without two back-calculated results: the CV is unavailable
        cv_text <- pct_limit(st$calc.cv, st$cv.limit)
        cv_text[cv_text == '' & st$n.planned >= 2 & st$n > 0] <- t('quality.cv_unavailable')
        standards <- name(data.frame(num(st$conc), dash(num(st$od.mean, 4)), dash(num(st$calc.mean)),
                                     fail(dash(cv_text), cv_failed),
                                     fail(dash(pct_limit(st$bias, st$bias.limit)), bias_failed),
                                     sprintf('%g', st$bias.limit),
                                     fail(standard_status(st$status, lang, bias_failed, cv_failed), !st$pass)),
                          c('col.conc', 'col.od_mean', 'col.calc', 'col.calc_cv', 'col.bias', 'col.limit',
                            'col.pass'))
        # The wells of the levels against the plan, apart: only when a level has fewer back-calculated
        # wells than planned
        deviates <- st$n.calc < st$n.planned
        if (any(deviates)) {
            lost <- if (is.null(st$lost)) rep('', nrow(st)) else vapply(st$lost, lost_wells_text, '', lang = lang)
            wells <- name(data.frame(num(st$conc), st$n.planned, st$n, st$n.calc,
                                     if (highlight) html_escape(lost) else lost),
                          c('col.conc', 'col.n_planned', 'col.n_fitted', 'col.n_calc', 'col.lost'))
            rownames(wells) <- NULL
            wells_deviating <- wells[deviates, , drop = FALSE]
            rownames(wells_deviating) <- NULL
        }
    }

    qc <- NULL
    if (!is.null(quality$qc)) {
        q <- quality$qc$levels
        # A level planned on the plate without a well with a value says why (e.g. at the blank), so that it
        # is not mistaken for a level out of its limits
        verdict <- mark(q$pass)
        w <- quality$qc$wells
        none <- is.na(q$mean)
        if (any(none) && !is.null(w$flag)) {
            flags <- vapply(q$id[none], function(i) paste(unique(stats::na.omit(w$flag[w$id == i])), collapse = '; '),
                            '')
            verdict[none] <- paste(verdict[none], no_value_text(flags, FALSE, lang))
        }
        qc <- name(data.frame(q$id, num(q$nominal), q$n, q$n.pass, num(q$mean), pct(q$cv),
                              pct_limit(q$bias, q$bias.limit),
                              sprintf('%g', q$bias.limit), verdict),
                   c('col.id', 'col.nominal', 'col.count', 'col.n_pass', 'col.mean', 'col.cv', 'col.bias',
                     'col.limit', 'col.pass'))
    }

    # Technical replicates: one row per sample at one dilution, their precision against the limit
    samples <- NULL
    if (!is.null(quality$samples)) {
        s <- quality$samples
        id_cols <- setdiff(filled(setdiff(names(s), sample_value_columns()), s), hide)
        cv_failed <- s$cv.status == 'high_cv'
        status <- unname(c(ok = t('flag.ok'), high_cv = t('flag.high_cv'),
                           not_assessable = t('value.not_assessable'))[s$cv.status])
        # The exploratory values (see assess_estimates()) count the wells with a value and give their origin
        estimates <- !is.null(s$sources)
        # A set measured without a value says why, so that it is not mistaken for a sample not measured
        none <- !is.na(s$n.quantified) & s$n.quantified == 0
        flags <- if (is.null(s$flag)) rep(NA_character_, nrow(s)) else s$flag
        status[none] <- no_value_text(flags[none], estimates, lang)
        samples <- data.frame(as_text(s[id_cols]), s$n, s$n.quantified, conc(s$mean), conc(s$sd),
                              fail(pct_limit(s$cv, s$cv.limit), cv_failed), sprintf('%g', s$cv.limit),
                              fail(if (highlight) html_escape(status) else status, cv_failed))
        keys <- c(id_keys(id_cols), 'col.count', if (estimates) 'col.n_value' else 'col.n_quant', 'col.mean',
                  'col.sd', 'col.cv', 'col.cv_limit', 'col.precision')
        if (estimates) {
            samples$sources <- if (highlight) html_escape(s$sources) else s$sources
            keys <- c(keys, 'col.sources')
        }
        samples <- name(samples, keys)
    }

    # Dilutions, one row per sample: the dilutions measured and the number compared, the mean over the
    # dilutions compared, the CV between them and the verdict, which names the criterion failed (the CV, or the
    # deviation of a dilution shown in the details); then the samples of which fewer than two dilutions have
    # values. The dilutions measured come from the sets of each sample and dilution, whatever the grouping of
    # the summary
    dilution <- NULL
    dilution_detail <- NULL
    d <- quality$dilution
    lost <- quality$dilution_na
    sets <- if (!is.null(quality$sets)) quality$sets else quality$samples
    if (!is.null(d) || !is.null(lost)) {
        key_cols <- if (!is.null(d)) setdiff(names(d), dilution_value_columns()) else names(lost)
        id_cols <- setdiff(filled(key_cols, d, lost), hide)
        estimates <- !is.null(quality$samples$sources)
        # Each dilution of these samples: those compared, and those measured but not compared
        x <- dilution_detail_rows(d, lost, sets, key_cols)
        x_key <- if (!is.null(x)) row_keys(x, key_cols) else character(0)
        measured <- function(k, compared) {
            if (k %in% x_key) dilution_range(x$dilution[x_key == k]) else dilution_range(compared)
        }
        rows <- NULL
        if (!is.null(d)) {
            key <- row_keys(d, key_cols)
            first <- !duplicated(key)
            per_sample <- function(f) {
                vapply(unique(key), function(k) f(d[key == k, , drop = FALSE]), FUN.VALUE = f(d[1, ]),
                       USE.NAMES = FALSE)
            }
            dev_failed <- per_sample(function(x) any(exceeds_limit(x$deviation, criteria$dilution_bias)))
            cv_failed <- exceeds_limit(d$cv[first], criteria$dilution_cv)
            verdict <- ifelse(d$pass[first], t('quality.pass'),
                              ifelse(cv_failed & dev_failed, t('quality.dilution_fail_both'),
                                     ifelse(cv_failed, t('quality.dilution_fail_cv'),
                                            t('quality.dilution_fail_deviation'))))
            rows <- data.frame(as_text(d[first, id_cols, drop = FALSE]),
                               vapply(unique(key), function(k) measured(k, d$dilution[key == k]), '',
                                      USE.NAMES = FALSE),
                               per_sample(function(x) as.character(length(unique(x$dilution)))),
                               conc(d$overall[first]),
                               fail(pct_limit(d$cv[first], criteria$dilution_cv), cv_failed),
                               fail(verdict, !d$pass[first]))
        }
        if (!is.null(lost) && all(id_cols %in% names(lost))) {
            empty <- rep('', nrow(lost))
            lost_key <- row_keys(lost, key_cols)
            # A sample without a value at any of its dilutions says why, like its replicate sets
            status <- rep(t('value.not_assessable'), nrow(lost))
            if (!is.null(sets) && all(key_cols %in% names(sets)) && !is.null(sets$n.quantified)) {
                set_key <- row_keys(sets, key_cols)
                none <- vapply(lost_key, function(k) all(sets$n.quantified[set_key == k] == 0), logical(1))
                if (any(none)) {
                    set_flags <- if (is.null(sets$flag)) rep(NA_character_, nrow(sets)) else sets$flag
                    flags <- vapply(lost_key[none], function(k) {
                        f <- stats::na.omit(set_flags[set_key == k])
                        paste(unique(unlist(strsplit(f, '; ', fixed = TRUE))), collapse = '; ')
                    }, '')
                    status[none] <- no_value_text(flags, estimates, lang)
                }
            }
            if (highlight) status <- html_escape(status)
            unassessed <- data.frame(as_text(lost[id_cols]),
                                     vapply(lost_key, measured, '', compared = numeric(0), USE.NAMES = FALSE),
                                     rep('0', nrow(lost)), empty, empty, status)
            rows <- if (is.null(rows)) unassessed else rbind(stats::setNames(rows, names(unassessed)), unassessed)
        }
        dilution <- name(rows, c(id_keys(id_cols), 'col.df_measured', 'col.n_compared', 'col.mean_dilutions',
                                 'col.cv_between', 'col.pass'))
        rownames(dilution) <- NULL

        # Each dilution of the samples above: the dilutions compared with their deviation, and those
        # measured but not compared with the reason (no value, or a single dilution with values)
        if (!is.null(x) && all(id_cols %in% names(x))) {
            exceeds <- x$compared & exceeds_limit(x$deviation, criteria$dilution_bias)
            deviation <- pct_limit(x$deviation, criteria$dilution_bias)
            none <- !x$compared & !is.na(x$n.quantified) & x$n.quantified == 0
            unassessed <- !x$compared & !none & is.na(x$mean)
            deviation[none] <- no_value_text(x$flag[none], estimates, lang)
            deviation[unassessed] <- t('value.not_assessable')
            if (highlight) deviation[!x$compared] <- html_escape(deviation[!x$compared])
            counts <- function(v) ifelse(is.na(v), '', as.character(v))
            dilution_detail <- name(data.frame(as_text(x[id_cols]), as.character(x$dilution),
                                               counts(x$n), counts(x$n.quantified), conc(x$mean), conc(x$overall),
                                               fail(deviation, exceeds)),
                                    c(id_keys(id_cols), 'col.df', 'col.count', 'col.n_quant', 'col.mean_replicates',
                                      'col.mean_dilutions', 'col.deviation_short'))
            rownames(dilution_detail) <- NULL
        }
    }

    curve <- NULL
    cv <- quality$curve
    if (!is.null(cv)) {
        curve <- name(data.frame(c(t('quality.r2'), t('quality.sigma'), t('quality.lof')),
                                 c(sprintf('%.4f', cv$r2), num(cv$sigma),
                                   if (is.na(cv$lof_p)) '' else num(cv$lof_p, 2))),
                      c('quality.parameter', 'quality.value'))
    }

    list(standards = standards, wells = wells, wells_deviating = wells_deviating, qc = qc, samples = samples,
         dilution = dilution, dilution_detail = dilution_detail, curve = curve)
}


#' Dilutions of a Sample as a Range
#'
#' The lowest and the highest dilution factor with the number of dilutions,
#' so that the column stays narrow however many dilutions a sample has; each
#' dilution is in the details of the dilutions.
#'
#' @param dilution Dilution factors of one sample.
#'
#' @return One string, e.g. `"10–1000 (4)"`; the factor alone for a
#'   single one.
#' @keywords internal
dilution_range <- function(dilution) {
    x <- sort(unique(dilution[!is.na(dilution)]))
    if (length(x) == 0) return('')
    if (length(x) == 1) return(as.character(x))
    sprintf('%s\u2013%s (%d)', as.character(x[1]), as.character(x[length(x)]), length(x))
}


#' Reason Why a Replicate Set Has No Value
#'
#' The range status of its wells (see [FLAGS]) without the statuses of the
#' set and of the sample (`High CV`, `Dilution non-linear`).
#'
#' @param flags Flags of the sets (codes separated by `"; "`).
#' @param estimates `TRUE` for the exploratory values (see
#'   [assess_estimates()]): "no value" instead of "no result".
#' @param lang Language code.
#'
#' @return Character vector, one text per set, e.g. `"No result (< LLOQ)"`.
#' @keywords internal
no_value_text <- function(flags, estimates = FALSE, lang = 'en') {
    label <- tr(if (estimates) 'summary.no_value' else 'summary.no_result', lang)
    set_level <- c(FLAGS$ok, FLAGS$high_cv, FLAGS$nonlinear)
    vapply(as.character(flags), function(f) {
        codes <- if (is.na(f)) character(0) else strsplit(f, '; ', fixed = TRUE)[[1]]
        codes <- unique(codes[!codes %in% set_level])
        if (length(codes) == 0) return(label)
        paste0(label, ' (', translate_flags(paste(codes, collapse = '; '), lang), ')')
    }, '', USE.NAMES = FALSE)
}


#' Lost Wells of a Standard Level as Text
#'
#' @param lost The wells of a level without a back-calculated concentration
#'   (an element of `lost` of [assess_standards()]).
#' @param lang Language code.
#'
#' @return One string: `well: reason` for each well, joined by semicolons
#'   (the reason given by the user for an exclusion, the codes of
#'   [inverse_reason()] for a failed inverse); empty without lost wells.
#' @keywords internal
lost_wells_text <- function(lost, lang = 'en') {
    if (is.null(lost) || nrow(lost) == 0) return('')
    reason <- vapply(seq_len(nrow(lost)), function(i) {
        r <- lost$reason[i]
        if (identical(r, 'excluded')) {
            comment <- lost$comment[i]
            return(if (is.na(comment) || !nzchar(comment)) tr('lost.excluded_plain', lang) else
                tr('lost.excluded', lang, reason = comment))
        }
        if (r %in% c('missing', 'od_le_blank')) return(tr(paste0('lost.', r), lang))
        tr(paste0('backcalc.', r), lang)
    }, '')
    key <- as.character(lost$key)
    paste(ifelse(is.na(key), reason, paste0(key, ': ', reason)), collapse = '; ')
}


#' Status of a Standard Level for Display
#'
#' @param status Codes from [assess_standards()].
#' @param lang Language code.
#' @param bias_failed,cv_failed Logical vectors along `status`: the mean bias
#'   or the CV of the level exceeds its limit. A failed level (`"fail"`) is
#'   marked with the criterion it fails; without them, with the mark alone.
#'
#' @return Character vector: the mark of accepted levels, the mark and the
#'   failed criterion of failed levels, a short text for the other statuses.
#' @keywords internal
standard_status <- function(status, lang = 'en', bias_failed = NULL, cv_failed = NULL) {
    keys <- c(pass = 'quality.pass', fail = 'quality.fail', incomplete = 'quality.status_incomplete',
              pass_no_cv = 'quality.status_pass_no_cv', pass_singlet = 'quality.status_pass_singlet',
              singlet = 'quality.status_singlet', replicate_lost = 'quality.status_replicate_lost',
              no_points = 'quality.status_no_points',
              outside_interval = 'quality.status_outside_interval')
    out <- vapply(status, function(x) tr(keys[[x]], lang), '', USE.NAMES = FALSE)
    if (!is.null(bias_failed) && !is.null(cv_failed)) {
        by_bias <- status == 'fail' & bias_failed & !cv_failed
        by_cv <- status == 'fail' & cv_failed & !bias_failed
        by_both <- status == 'fail' & bias_failed & cv_failed
        out[by_bias] <- tr('quality.status_fail_bias', lang)
        out[by_cv] <- tr('quality.status_fail_cv', lang)
        out[by_both] <- tr('quality.status_fail_both', lang)
    }
    out
}


#' Verdict Lines of a Quality Assessment
#'
#' @param result Output of [calculate()].
#' @param lang Language code.
#' @param sample_warnings Warnings of the samples (list of messages, see
#'   [assess_samples()]) that replace those of [calculate()]; `NULL`
#'   keeps the warnings of [calculate()].
#'
#' @return A list with `title`, `range`, `levels`, `reasons` and `warnings`
#'   (character).
#' @keywords internal
quality_summary <- function(result, lang = 'en', sample_warnings = NULL) {
    q <- result$quality
    cal <- q$calibration
    warnings <- q$warnings
    if (!is.null(sample_warnings)) {
        warnings <- c(Filter(function(m) !m$key %in% sample_warning_keys(), warnings), sample_warnings)
    }
    title <- if (identical(q$background, 'unavailable')) 'quality.background_unavailable' else
        if (q$accepted) 'quality.accepted' else 'quality.rejected'
    lloq <- signif(result$calibration_range[1], 3)
    uloq <- signif(result$calibration_range[2], 3)
    # A rejected calibration has no quantification range: the range applied to the samples is not reportable
    range <- if (isTRUE(cal$accepted)) tr('quality.range', lang, lloq = lloq, uloq = uloq) else
        tr('quality.range_rejected', lang, lloq = lloq, uloq = uloq)
    # The rejection of the calibration is told by the line of the levels
    reasons <- Filter(function(m) !identical(m$key, 'quality.reason_calibration'), q$reasons)
    list(title = tr(title, lang),
         range = range,
         levels = tr('quality.levels', lang, n = cal$n_pass, total = cal$n_levels, needed = cal$n_needed),
         reasons = message_text(reasons, lang),
         warnings = message_text(warnings, lang))
}


#' Individual Standard Points for Display
#'
#' The standards used in the fit with their back-calculated concentrations,
#' and in their places the points excluded by the user (without a
#' back-calculated concentration, in grey for tables rendered as HTML; the
#' reason is in the wells deviating from the plan), sorted by decreasing
#' concentration, then in the order of the plate: an exclusion does not move a
#' row. A point deviates from the acceptance criteria if its bias exceeds the
#' bias limit of its level in the standards table (`std_bias`, `std_bias_edge`
#' at the boundary calibrators, see [assess_standards()]).
#'
#' @param result Output of [calculate()].
#' @param lang Language code.
#' @param highlight If `TRUE`, the biases of deviating points are wrapped in
#'   `<span class="crit-fail">`, for tables rendered as HTML.
#'
#' @return A data.frame with translated column names: level name, position,
#'   nominal concentration, OD as measured and after the background
#'   correction, back-calculated concentration, bias (%) and
#'   absolute error (back-calculated minus nominal); when some points have a
#'   signal at or below the background, a column marking them.
#' @keywords internal
standard_points_table <- function(result, lang = 'en', highlight = FALSE) {
    std <- result$standard_data
    ex <- result$exclusions
    if (is.null(ex)) ex <- data.frame(key = character(0), conc = numeric(0), OD = numeric(0), reason = character(0))
    # Three significant digits without scientific notation (small errors near 0)
    num <- function(x) ifelse(is.na(x), '', trimws(formatC(x, digits = 3, format = 'fg')))
    raw <- if ('OD.raw' %in% names(std)) std$OD.raw else std$OD + result$nc_value
    # The points of the fit, then those excluded by the user; sorted below
    pts <- data.frame(key = c(as.character(std$.key), as.character(ex$key)), conc = c(std$conc, ex$conc),
                      OD = c(std$OD, ex$OD), raw = c(raw, ex$OD + result$nc_value),
                      excluded = c(rep(FALSE, nrow(std)), rep(TRUE, nrow(ex))),
                      comment = c(rep(NA_character_, nrow(std)), as.character(ex$reason)))
    calc <- ifelse(pts$excluded, NA_real_, inverse_fun(result$fit, pts$OD))
    bias <- 100 * (calc - pts$conc) / pts$conc
    # The limit of the level, as in the standards table (see assess_standards())
    criteria <- if (is.null(result$quality$criteria)) qc_criteria() else result$quality$criteria
    st <- result$quality$standards
    limit <- if (is.null(st)) {
        ifelse(pts$conc %in% range(std$conc), criteria$std_bias_edge, criteria$std_bias)
    } else {
        st$bias.limit[match(pts$conc, st$conc)]
    }
    bias_text <- pct_limit(bias, limit)
    if (highlight) {
        failed <- !pts$excluded & !within_limit(bias, limit)
        bias_text <- ifelse(failed, paste0('<span class="crit-fail">', bias_text, '</span>'), bias_text)
    }
    # The IDs of the levels of the whole plan, as in every other table
    level_map <- if (is.null(result$standard_levels)) pts$conc else result$standard_levels
    out <- data.frame(standard = standard_names(pts$conc, level_map), key = pts$key, conc = num(pts$conc),
                      raw = sprintf('%.4f', pts$raw), OD = sprintf('%.4f', pts$OD), calc = num(calc),
                      bias = bias_text, error = num(calc - pts$conc))
    cols <- c('exclusion.standard', 'exclusion.key', 'col.nominal', 'col.od_raw', 'col.od_corrected', 'col.calc',
              'col.bias', 'col.error')
    # The signal at or below the background, as for the samples and the quality controls
    at_blank <- !is.na(pts$OD) & pts$OD <= 0
    if (any(at_blank)) {
        out$at_blank <- ifelse(at_blank, '\u2713', '')
        cols <- c(cols, 'col.od_le_blank')
    }
    # The points excluded by the user in grey; why a point has no back-calculated concentration is told
    # in the wells deviating from the plan
    if (highlight && any(pts$excluded)) {
        grey <- function(x) ifelse(pts$excluded & nzchar(x), paste0('<span class="pt-excluded">', x, '</span>'), x)
        out[] <- lapply(out, grey)
    }
    # By decreasing concentration, then in the order of the plate
    plate <- match(pts$key, result$standard_keys)
    out <- out[order(-pts$conc, plate, seq_len(nrow(pts))), , drop = FALSE]
    rownames(out) <- NULL
    names(out) <- vapply(cols, tr, '', lang = lang)
    out
}


#' Box of an Unavailable Background
#'
#' Background subtraction was chosen, but no well of the chosen roles is
#' usable: the verdict and the concentrations are suspended until a well is
#' restored or "no background subtraction" is chosen.
#'
#' @param lang Language code.
#'
#' @return A shiny tag.
#' @keywords internal
background_unavailable_ui <- function(lang) {
    shiny::div(class = 'quality-verdict background-unavailable',
               shiny::div(class = 'alert alert-danger',
                          shiny::h4(shiny::icon('circle-xmark'), ' ', tr('quality.background_unavailable', lang)),
                          shiny::p(tr('quality.background_unavailable_hint', lang))))
}


#' Criteria Inputs: Codes, Defaults and Scaling
#'
#' The limits of the standards are used in the standard curve step, those of
#' the samples, quality controls and dilutions in the result summary step.
#' @keywords internal
criteria_fields <- function() {
    d <- qc_criteria()
    fields <- data.frame(
        name = c('std_bias', 'std_bias_edge', 'cv', 'cv_edge', 'min_fraction', 'min_levels',
                 'sample_cv', 'sample_cv_edge',
                 'qc_bias', 'qc_bias_edge', 'qc_fraction', 'qc_level_fraction', 'dilution_bias', 'dilution_cv'),
        scale = c(1, 1, 1, 1, 100, 1, 1, 1, 1, 1, 100, 100, 1, 1),
        group = c(rep('standards', 6), 'replicates', 'replicates', rep('qc', 4), 'dilution', 'dilution')
    )
    fields$part <- ifelse(fields$group == 'standards', 'standards', 'samples')
    fields$default <- vapply(fields$name, function(n) d[[n]], 0) * fields$scale
    fields
}


#' Acceptance Criteria Module
#'
#' The type of analysis, chosen in the data import step before the file
#' (`mod_criteria_type_ui()`), sets the acceptance criteria (see
#' [analysis_types()]): the presets fix every limit and rule, the custom type
#' takes them from an editor (`mod_criteria_edit_ui()`, a tab of the data
#' import step shown for this type only), starting from the values of LBA.
#' The standard curve and result summary steps show the criteria applied, for
#' reference (`mod_criteria_view_ui()`, the standards or the samples part).
#'
#' @param id Module id.
#' @param lang Language code.
#' @param part `"standards"` or `"samples"`.
#'
#' @param analysis Reactive with the imported analysis (see [analysis_file]),
#'   `NULL` for none: its type and custom criteria are restored.
#'
#' @return `mod_criteria_server()` returns a list of reactives: `criteria`
#'   (a `lin_criteria` object; stops silently while no type is chosen),
#'   `type` (the code of the type of analysis) and `state` (the type and the
#'   custom criteria for the analysis file).
#' @name mod_criteria
#' @keywords internal
NULL

#' @rdname mod_criteria
mod_criteria_type_ui <- function(id, lang) {
    ns <- shiny::NS(id)
    t <- function(key) tr(key, lang)
    types <- analysis_types()
    sidebar_group(
        with_tooltip(t('crit.type'), t('crit.type_help')), 'flask',
        shiny::radioButtons(ns('type'), NULL,
                            choices = stats::setNames(types, vapply(paste0('crit.preset_', types), t, '')),
                            selected = 'none', width = '100%')
    )
}

#' Rules of the Criteria: Input Choices
#' @keywords internal
criteria_rule_choices <- function(rule, lang) {
    codes <- switch(rule, edge_levels = edge_level_rules(), replicate_loss = replicate_loss_rules(),
                    single_replicate = single_replicate_rules(), range = c('accepted', 'all'),
                    singlets = c('accept', 'reject'))
    stats::setNames(codes, vapply(paste0('crit.', rule, '_', codes), tr, '', lang = lang))
}

#' @rdname mod_criteria
mod_criteria_edit_ui <- function(id, lang) {
    ns <- shiny::NS(id)
    t <- function(key) tr(key, lang)
    fields <- criteria_fields()
    # One criterion per row: a short label on the left, the value on the right
    inputs <- function(group) {
        f <- fields[fields$group == group, ]
        lapply(seq_len(nrow(f)), function(i) {
            id <- ns(f$name[i])
            shiny::div(class = 'crit-row',
                       shiny::tags$label(`for` = id, t(paste0('crit.', f$name[i]))),
                       shiny::numericInput(id, NULL, value = round(f$default[i], 1), min = 0, step = 1))
        })
    }
    rule <- function(name, selected) {
        shiny::radioButtons(ns(name), with_tooltip(t(paste0('crit.', name)), t(paste0('crit.', name, '_help'))),
                            choices = criteria_rule_choices(name, lang), selected = selected, width = '100%')
    }
    subtitle <- function(key) shiny::div(class = 'crit-subtitle', t(key))
    fill <- function(preset) {
        shiny::actionButton(ns(paste0('fill_', preset)), t(paste0('crit.preset_', preset)),
                            icon = shiny::icon('rotate-left'), class = 'btn-sm btn-outline-secondary')
    }
    shiny::div(
        class = 'step-view crit-editor',
        shiny::p(class = 'text-muted', t('crit.custom_intro')),
        shiny::div(class = 'crit-fill', shiny::span(t('crit.fill')), fill('ich_m10'), fill('colorimetric')),
        bslib::layout_columns(
            col_widths = bslib::breakpoints(sm = 12, lg = 6),
            shiny::div(
                shiny::h5(shiny::icon('vial'), ' ', t('crit.group_standards')),
                inputs('standards'),
                rule('edge_levels', 'plan'),
                rule('singlets', 'accept'),
                rule('replicate_loss', 'documented'),
                rule('range', 'accepted')
            ),
            shiny::div(
                shiny::h5(shiny::icon('clipboard-check'), ' ', t('crit.group_samples')),
                subtitle('crit.group_replicates'), inputs('replicates'),
                subtitle('crit.group_qc'), inputs('qc'),
                subtitle('crit.group_dilution'), inputs('dilution'),
                rule('single_replicate', 'report')
            )
        )
    )
}

#' @rdname mod_criteria
mod_criteria_view_ui <- function(id, lang, part = c('standards', 'samples')) {
    part <- match.arg(part)
    ns <- shiny::NS(id)
    t <- function(key) tr(key, lang)
    sidebar_group(with_tooltip(t('crit.title'), t(paste0('crit.note_', part))),
                  if (part == 'standards') 'vial' else 'clipboard-check',
                  shiny::uiOutput(ns(paste0('view_', part))))
}

#' Acceptance Criteria Applied, for Reference
#'
#' The type of analysis and the limits and rules of one part of the criteria,
#' as text in the layout of the inputs.
#'
#' @param criteria A `lin_criteria` object (not used for the type `none`).
#' @param type Code of the type of analysis (see [analysis_types()]).
#' @param part `"standards"` or `"samples"`.
#' @param lang Language code.
#'
#' @return A shiny tag list.
#' @keywords internal
criteria_view <- function(criteria, type, part = c('standards', 'samples'), lang = 'en') {
    part <- match.arg(part)
    t <- function(key) tr(key, lang)
    if (is.null(type) || type == 'none') {
        return(shiny::p(class = 'text-muted small', t('crit.not_selected')))
    }
    fields <- criteria_fields()
    values <- function(group) {
        f <- fields[fields$group == group, ]
        lapply(seq_len(nrow(f)), function(i) {
            shiny::div(class = 'crit-row',
                       shiny::tags$span(class = 'crit-label', t(paste0('crit.', f$name[i]))),
                       shiny::tags$span(class = 'crit-value', format(round(criteria[[f$name[i]]] * f$scale[i], 1))))
        })
    }
    rule <- function(name) {
        value <- criteria[[name]]
        if (name == 'singlets') value <- if (isTRUE(value)) 'accept' else 'reject'
        choices <- criteria_rule_choices(name, lang)
        shiny::div(class = 'crit-rule',
                   shiny::div(class = 'crit-label', t(paste0('crit.', name))),
                   shiny::div(class = 'crit-rule-value', names(choices)[choices == value]))
    }
    subtitle <- function(key) shiny::div(class = 'crit-subtitle', t(key))
    content <- if (part == 'standards') {
        shiny::tagList(values('standards'), rule('edge_levels'), rule('singlets'), rule('replicate_loss'),
                       rule('range'))
    } else {
        shiny::tagList(subtitle('crit.group_replicates'), values('replicates'),
                       subtitle('crit.group_qc'), values('qc'),
                       subtitle('crit.group_dilution'), values('dilution'),
                       rule('single_replicate'))
    }
    shiny::tagList(
        shiny::div(class = 'crit-type', shiny::icon('flask'), ' ', t(paste0('crit.preset_', type))),
        content,
        shiny::p(class = 'text-muted small crit-source', t('crit.view_note'))
    )
}

#' Acceptance Criteria as a Table
#'
#' For the report of a custom type of analysis: the limits and rules of the
#' editor of the criteria (see `mod_criteria_edit_ui()`), one per row, under
#' their group (standards, replicates, quality controls, dilution
#' linearity); the rule of a sample with one usable replicate goes with the
#' replicates.
#'
#' @param criteria A `lin_criteria` object (see [qc_criteria()]).
#' @param lang Language code.
#'
#' @return A data.frame with the group, the criterion and its value (text),
#'   with translated column names.
#' @keywords internal
criteria_table <- function(criteria, lang = 'en') {
    t <- function(key) tr(key, lang)
    fields <- criteria_fields()
    rule <- function(name) {
        value <- criteria[[name]]
        if (name == 'singlets') value <- if (isTRUE(value)) 'accept' else 'reject'
        choices <- criteria_rule_choices(name, lang)
        names(choices)[choices == value]
    }
    rows <- function(group, key, rules = character(0)) {
        f <- fields[fields$group == group, ]
        data.frame(group = t(key),
                   criterion = vapply(paste0('crit.', c(f$name, rules)), t, '', USE.NAMES = FALSE),
                   value = c(vapply(seq_len(nrow(f)), function(i) {
                       format(round(criteria[[f$name[i]]] * f$scale[i], 1))
                   }, ''), vapply(rules, rule, '', USE.NAMES = FALSE)))
    }
    out <- rbind(rows('standards', 'crit.group_standards', c('edge_levels', 'singlets', 'replicate_loss', 'range')),
                 rows('replicates', 'crit.group_replicates', 'single_replicate'),
                 rows('qc', 'crit.group_qc'),
                 rows('dilution', 'crit.group_dilution'))
    names(out) <- c(t('report.crit_group'), t('report.crit_criterion'), t('report.crit_value'))
    out
}

#' @rdname mod_criteria
mod_criteria_server <- function(id, lang, analysis = shiny::reactive(NULL)) {
    shiny::moduleServer(id, function(input, output, session) {
        fields <- criteria_fields()

        type <- shiny::reactive(if (is.null(input$type)) 'none' else input$type)

        # The editor of the custom criteria is filled with the values of a preset, rules included
        fill <- function(cr, digits = 1) {
            for (i in seq_len(nrow(fields))) {
                value <- round(cr[[fields$name[i]]] * fields$scale[i], digits)
                shiny::updateNumericInput(session, fields$name[i], value = value)
            }
            for (name in c('edge_levels', 'replicate_loss', 'range', 'single_replicate')) {
                shiny::updateRadioButtons(session, name, selected = cr[[name]])
            }
            shiny::updateRadioButtons(session, 'singlets', selected = if (isTRUE(cr$singlets)) 'accept' else 'reject')
        }
        shiny::observeEvent(input$fill_ich_m10, fill(preset_criteria('ich_m10')))
        shiny::observeEvent(input$fill_colorimetric, fill(preset_criteria('colorimetric')))
        shiny::observeEvent(analysis(), {
            shiny::updateRadioButtons(session, 'type', selected = analysis()$type)
            if (!is.null(analysis()$criteria)) fill(analysis()$criteria, digits = 6)
        })

        criteria <- shiny::reactive({
            shiny::req(type() != 'none')
            if (type() != 'custom') return(preset_criteria(type()))
            values <- lapply(seq_len(nrow(fields)), function(i) {
                v <- input[[fields$name[i]]]
                if (is.null(v)) fields$default[i] / fields$scale[i] else v / fields$scale[i]
            })
            names(values) <- fields$name
            rule <- function(name, default) if (is.null(input[[name]])) default else input[[name]]
            values$edge_levels <- rule('edge_levels', 'plan')
            values$singlets <- rule('singlets', 'accept') == 'accept'
            values$replicate_loss <- rule('replicate_loss', 'documented')
            values$range <- rule('range', 'accepted')
            values$single_replicate <- rule('single_replicate', 'report')
            with_validation(do.call(qc_criteria, values), 'common.calc_error', lang)
        })

        for (part in c('standards', 'samples')) local({
            p <- part
            output[[paste0('view_', p)]] <- shiny::renderUI({
                if (type() == 'none') return(criteria_view(NULL, 'none', p, lang))
                criteria_view(criteria(), type(), p, lang)
            })
        })

        state <- shiny::reactive({
            custom <- if (type() == 'custom') tryCatch(criteria(), error = function(e) NULL)
            list(type = type(), criteria = custom)
        })

        list(criteria = criteria, type = type, state = state)
    })
}

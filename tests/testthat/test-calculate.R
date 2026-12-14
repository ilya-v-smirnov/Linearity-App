scenarios <- expand.grid(dataset = names(sample_files),
                         model = c('LIN', 'QUAD', 'LRM', 'QRM'),
                         linear = c(FALSE, TRUE),
                         stringsAsFactors = FALSE)

test_that('sample concentrations lie on the plotted calibration curve', {
    for (i in seq_len(nrow(scenarios))) {
        s <- scenarios[i, ]
        info <- paste(s, collapse = ' / ')
        data <- load_sample(s$dataset)
        r <- calculate(data, s$model, linear = s$linear, criteria = accept_any())
        ok <- r$result$flag == 'OK'
        expect_gt(sum(ok), 0)

        od_on_curve <- curve_fun(r$fit, r$result$conc[ok] / r$result$dilution[ok])
        net_od <- subtract_nc(data, r$nc_value)
        net_od <- net_od$OD[net_od$type == 'sample'][ok]
        expect_equal(od_on_curve, net_od, tolerance = 1e-8, info = info)
    }
})

test_that('only concentrations within the calibration range are reported', {
    for (i in seq_len(nrow(scenarios))) {
        s <- scenarios[i, ]
        info <- paste(s, collapse = ' / ')
        r <- calculate(load_sample(s$dataset), s$model, linear = s$linear, criteria = accept_any())
        res <- r$result
        ok <- res$flag == 'OK'

        expect_true(all(res$flag %in% unlist(FLAGS)), info = info)
        expect_true(all(is.na(res$conc[!ok])), info = info)
        expect_false(any(is.na(res$conc[ok])), info = info)
        undiluted <- res$conc[ok] / res$dilution[ok]
        expect_true(all(undiluted >= r$calibration_range[1] * (1 - 1e-9)), info = info)
        expect_true(all(undiluted <= r$calibration_range[2] * (1 + 1e-9)), info = info)
    }
})

test_that('samples below the background are flagged, not reported as zero', {
    r <- calculate(load_sample('griess'), 'LRM')
    m0 <- r$result[r$result$sample.name == 'M0', ]
    expect_equal(unique(m0$flag), 'OD <= blank')
    expect_true(all(is.na(m0$conc)))
    expect_false(any(r$result$conc == 0, na.rm = TRUE))
    expect_match(message_text(r$notes), 'OD <= blank (4)', fixed = TRUE, all = FALSE)
})

test_that('standards with missing OD are excluded from the fit and reported', {
    r <- calculate(load_sample('elisa'), 'LRM')
    expect_equal(nrow(r$excluded_standards), 1)
    expect_equal(r$excluded_standards$reason, 'Missing OD')
    expect_equal(nrow(r$standard_data), 13)
    expect_match(message_text(r$notes), 'excluded from the fit: Missing OD (1)', fixed = TRUE,
                 all = FALSE)
})

test_that('linear model is inverted exactly', {
    f <- function(x) 0.1 * x
    data <- synthetic_data(f, sample_od = c(0.25, 1, 2.5, 0.05, 5, -0.01))
    r <- calculate(data, 'LRM', linear = TRUE)
    expect_equal(r$result$conc[1:3], c(2.5, 10, 25))
    # on the original scale an OD below the blank is inverted, the range decides
    expect_equal(r$result$flag, c('OK', 'OK', 'OK', '< LLOQ', '> ULOQ', '< LLOQ'))
    expect_equal(r$result$OD.le.blank, c(rep(FALSE, 5), TRUE))
    # not reportable by the rule of the method
    ex <- calculate(data, 'LRM', linear = TRUE, at_blank = 'exclude')
    expect_equal(ex$result$flag, c('OK', 'OK', 'OK', '< LLOQ', '> ULOQ', 'OD <= blank'))
    expect_error(calculate(data, 'LIN', at_blank = 'zero'), 'Unknown rule')
})

test_that('a signal at the background is judged alike for calibrators, QC and samples', {
    # blanks 0.10; corrected OD = 0.02 * conc - 0.03: the lowest calibrator (1) reads -0.01
    conc <- c(1, 2, 4, 8, 16)
    od <- 0.10 + 0.02 * conc - 0.03
    data <- data.frame(type = c(rep('standard', 10), 'blank', 'blank', 'QC', 'sample'),
                       conc = c(conc, conc, NA, NA, 1, NA), dilution = c(rep(NA, 13), 1),
                       OD = c(od, od, 0.10, 0.10, 0.09, 0.09))
    r <- calculate(data, 'LIN', criteria = accept_any())
    # the calibrator at -0.01 is in the fit and its level is accepted ...
    expect_equal(nrow(r$standard_data), 10)
    expect_true(r$quality$standards$pass[r$quality$standards$conc == 1])
    expect_equal(r$calibration_range, c(1, 16))
    # ... so the same OD gives the same concentration for the QC and the sample
    expect_equal(r$qc$conc, 1, tolerance = 1e-8)
    expect_equal(r$qc$flag, 'OK')
    expect_true(r$qc$OD.le.blank)
    expect_equal(r$result$conc, 1, tolerance = 1e-8)
    expect_equal(r$result$flag, 'OK')
    expect_true(r$result$OD.le.blank)
    # a concentration within the range is not replaced by zero
    expect_equal(calculate(data, 'LIN', substitution = 'fixed', criteria = accept_any())$result$conc, 1, tolerance = 1e-8)
    # the three properties are kept apart
    cls <- LinearityApp:::classify_wells(r$fit, c(-0.01, -0.05, 0.1, NA), c(1, -1, 6.5, NA), c(1, 16))
    expect_equal(cls$at.blank, c(TRUE, TRUE, FALSE, FALSE))
    expect_equal(cls$inverse, c(NA, NA, NA, 'missing'))
    expect_equal(cls$range, c('within', 'below', 'within', NA))
    expect_equal(cls$flag, c('OK', '< LLOQ', 'OK', 'Missing OD'))
    # the table of the points marks the signal at the background; the tables of the results
    # show it through the corrected OD, while the result of calculate() keeps the property
    pts <- LinearityApp:::standard_points_table(r, 'en')
    expect_equal(sum(pts[['OD ≤ blank']] == '✓'), 2)
    expect_false('OD.le.blank' %in% names(localize_result(r$result)))
    expect_false('OD.le.blank' %in% names(localize_result(r$qc)))
    expect_lte(localize_result(r$result)$OD.corrected, 0)

    # not reportable: the calibrators at the background leave the fit, the QC and the sample get no value
    ex <- calculate(data, 'LIN', at_blank = 'exclude')
    expect_equal(nrow(ex$standard_data), 8)
    expect_equal(ex$excluded_standards$reason, rep('OD <= blank', 2))
    expect_match(message_text(ex$notes), 'excluded from the fit: OD <= blank (2)', fixed = TRUE, all = FALSE)
    expect_equal(nrow(ex$calibration_pool), 8)
    expect_equal(ex$qc$flag, 'OD <= blank')
    expect_true(is.na(ex$qc$conc))
    expect_equal(ex$result$flag, 'OD <= blank')
    expect_true(is.na(ex$result$conc))
    # zero for a signal at the background on an increasing curve
    zero <- calculate(data, 'LIN', at_blank = 'exclude', substitution = 'fixed')$result
    expect_true(is.na(zero$conc))
    expect_equal(zero$conc.est, 0)
    expect_equal(zero$value.source, 'Substituted')
    expect_equal(LinearityApp:::blank_rule_text(ex, 'en'), 'Not reportable')
    blocks <- LinearityApp:::report_blocks('detailed', date = '2026-11-21', title = 't', method = 'm',
                                           at_blank = LinearityApp:::blank_rule_text(ex, 'ru'),
                                           diagnostics = LinearityApp:::report_run_diagnostics(ex),
                                           model_table = get_coef_ci(ex$fit), result_table = ex$result)
    expect_equal(report_values(blocks)[[tr('report.at_blank', 'en')]], 'Не пригоден')

    # on log-log scales the rule does not apply: no inverse in any case
    lg <- calculate(data, 'LRM')
    expect_equal(lg$result$flag, 'OD <= blank')
    expect_equal(nrow(calculate(data, 'LRM', at_blank = 'range')$standard_data), 8)
    expect_null(LinearityApp:::blank_rule_text(lg, 'en'))
})

test_that('a weak signal on a decreasing curve is a high concentration, not zero', {
    conc <- c(1, 2, 4, 8, 16)
    od <- 1 - 0.05 * conc
    data <- data.frame(type = c(rep('standard', 10), 'blank', 'blank', 'sample'),
                       conc = c(conc, conc, NA, NA, NA), dilution = c(rep(NA, 12), 1),
                       OD = c(od + 0.1, od + 0.1, 0.1, 0.1, 0.05))
    r <- calculate(data, 'LIN', substitution = 'fixed', criteria = accept_any())
    expect_false(r$increasing)
    expect_equal(r$result$flag, '> ULOQ')
    expect_true(r$result$OD.le.blank)
    expect_true(is.na(r$result$conc))
    expect_match(message_text(r$notes), 'the curve decreases with the concentration', ignore.case = TRUE,
                 all = FALSE)
    # extrapolated above the highest calibrator: 21
    up <- calculate(data, 'LIN', extrapolate = 'above', criteria = accept_any())
    expect_true(is.na(up$result$conc))
    expect_equal(up$result$conc.est, 21, tolerance = 1e-8)
    expect_equal(up$result$value.source, 'Extrapolated')
    # without a signal at the background the column is left out
    data$OD[13] <- 0.5
    expect_false('OD.le.blank' %in% names(calculate(data, 'LIN')$result))
})

test_that('quadratic model uses the branch that contains the standards', {
    # Parabola with vertex at x = 25, standards on the rising branch (1..16)
    f <- function(x) -0.002 * x^2 + 0.1 * x + 0.02
    data <- synthetic_data(f, conc = c(1, 2, 4, 8, 12, 16), sample_od = f(c(3, 10, 15)) - 0.02)
    data$OD[data$type == 'sample'] <- f(c(3, 10, 15)) + 0.05
    r <- calculate(data, 'QRM', linear = TRUE)
    expect_equal(r$result$conc, c(3, 10, 15), tolerance = 1e-8)
    expect_true(is_monotonic(r$fit))
})

test_that('a quadratic curve that turns within the range gives no concentration', {
    # OD = 1 + (C - 3)^2: OD 2 matches C = 2 and C = 4
    f <- function(x) 1 + (x - 3)^2
    data <- synthetic_data(f, conc = c(1, 2, 3, 4, 5), sample_od = c(2, 10))
    r <- calculate(data, 'QUAD')
    expect_equal(unname(r$fit$par), c(10, -6, 1), tolerance = 1e-8)
    expect_false(r$monotonic)
    expect_false(is_monotonic(r$fit))
    expect_true(all(is.na(r$result$conc)))
    expect_equal(r$result$flag, rep(FLAGS$no_solution, 2))
    notes <- message_text(r$notes)
    expect_match(notes, 'Non-monotonic within calibration range: the quadratic curve turns at 3, inside 1\u20135',
                 fixed = TRUE, all = FALSE)
    # one warning for the curve, not one per standard level
    expect_false(any(grepl('Incomplete back-calculation', notes, fixed = TRUE)))
    expect_equal(LinearityApp:::inverse_reason(r$fit, 2), 'non_monotonic')
    expect_true(all(r$quality$standards$status == 'incomplete'))
    expect_false(r$quality$calibration$accepted)
    # the curve and the residuals can still be viewed
    expect_s3_class(LinearityApp:::plot_standard_curve(r), 'ggplot')
    expect_s3_class(LinearityApp:::plot_fitted_resid(r), 'ggplot')

    # an explicit interval on one side of the vertex chooses the branch
    left <- calculate(data, 'QUAD', interval = c(1, 3), criteria = accept_any())
    expect_true(left$monotonic)
    expect_equal(left$result$conc[1], 2, tolerance = 1e-8)
    expect_equal(left$calibration_range, c(1, 3))
    st <- left$quality$standards
    expect_equal(st$status[st$conc > 3], rep('outside_interval', 2))
    expect_match(message_text(left$notes), 'within the monotonic interval 1\u20133', fixed = TRUE, all = FALSE)

    right <- calculate(data, 'QUAD', interval = c(3, 5), criteria = accept_any())
    expect_equal(right$result$conc[1], 4, tolerance = 1e-8)
    # the bounds also apply to the range check: OD 10 is C = 6 on this branch
    expect_equal(right$result$flag, c(FLAGS$ok, FLAGS$above))
    expect_equal(right$calibration_range, c(3, 5))

    expect_error(calculate(data, 'QUAD', interval = c(3, 1)), 'monotonic interval')
    expect_error(calculate(data, 'QUAD', interval = c(10, 20)), 'monotonic interval')
    # the other models ignore the interval
    expect_null(calculate(synthetic_data(function(x) 0.1 * x), 'LIN', interval = c(1, 3))$interval)
})

test_that('the log-log quadratic curve is checked on the log scale of the concentration', {
    # log10(OD) = -0.5 + 1 * u - 1 * u^2 with u = log10(C): vertex at C = 10^0.5
    f <- function(x) 10^(-0.5 + log10(x) - log10(x)^2)
    data <- synthetic_data(f, conc = c(1, 2, 4, 8, 10), sample_od = f(1.5))
    r <- calculate(data, 'QRM')
    expect_false(r$monotonic)
    expect_equal(LinearityApp:::quad_vertex(r$fit)$conc, sqrt(10), tolerance = 1e-6)
    expect_true(is.na(r$result$conc))
    low <- calculate(data, 'QRM', interval = c(1, sqrt(10)), criteria = accept_any())
    expect_equal(low$result$conc, 1.5, tolerance = 1e-6)
})

test_that('a quadratic coefficient of zero gives the linear inverse', {
    std <- data.frame(conc = rep(c(1, 2, 4, 8, 16), 2), OD = rep(0.05 + 0.1 * c(1, 2, 4, 8, 16), 2))
    fit <- fit_curve(std, 'QUAD')
    # a tiny fitted c must not lose precision
    expect_lt(abs(fit$par[['c']]), 1e-10)
    expect_equal(inverse_fun(fit, 0.05 + 0.1 * c(3, 12)), c(3, 12), tolerance = 1e-8)
    fit$par[['c']] <- 0
    expect_true(is_monotonic(fit))
    expect_equal(inverse_fun(fit, 0.05 + 0.1 * c(3, 12)), c(3, 12), tolerance = 1e-8)
    # a horizontal line has no unique inverse
    fit$par[['b']] <- 0
    expect_true(all(is.na(inverse_fun(fit, c(0.2, 0.5)))))
    expect_equal(LinearityApp:::inverse_reason(fit, 0.5), 'flat')
})

test_that('dilution is applied after inverse prediction', {
    f <- function(x) 0.1 * x
    data <- synthetic_data(f, sample_od = c(1, 1))
    data$dilution[data$type == 'sample'] <- c(1, 7)
    r <- calculate(data, 'LRM', linear = TRUE)
    expect_equal(r$result$conc, c(10, 70))
})

test_that('background is the unrounded arithmetic mean of the background wells', {
    bg <- background_value(c(0.0784, 0.0753))
    expect_equal(bg$value, (0.0784 + 0.0753) / 2)
    expect_length(bg$notes, 0)
    # the same rule with a zero or negative value
    expect_equal(background_value(c(0.01, -0.01, 0.03))$value, mean(c(0.01, -0.01, 0.03)))
    expect_equal(background_value(c(0, 0.02))$value, 0.01)
    expect_error(background_value(c(NA, NA)), 'No valid OD')
})

test_that('unsupported models and too few levels are rejected', {
    data <- load_sample('bca')
    expect_error(calculate(data, 'deming'), 'Unknown model')

    f <- function(x) 0.1 * x
    few <- synthetic_data(f, conc = c(1, 2, 4))
    expect_s3_class(calculate(few, 'LRM', linear = TRUE)$model_direct, 'lin_fit')
    expect_error(calculate(few, 'QRM', linear = TRUE), 'At least 4')
})

test_that('coefficient table labels match the model terms', {
    r <- calculate(load_sample('bca'), 'QRM')
    tab <- get_coef_ci(r$model_direct)
    cf <- coef(r$fit$object)
    # log10(OD) = a + b*log10(C) + c*log10(C)^2
    expect_equal(tab$coef, c('a', 'b', 'c'))
    expect_equal(tab$est[tab$coef == 'a'], unname(cf['(Intercept)']))
    expect_equal(tab$est[tab$coef == 'b'], unname(cf['u']))
    expect_equal(tab$est[tab$coef == 'c'], unname(cf[grepl('^2', names(cf), fixed = TRUE)]))
    expect_true(all(tab$ci.lower < tab$est & tab$est < tab$ci.upper))
})

test_that('residual plot uses fitted ODs, not concentrations', {
    r <- calculate(load_sample('bca'), 'LRM')
    fr <- fit_residuals(r$fit)
    expect_equal(fr$fitted, unname(10^fitted(r$fit$object)))
    expect_equal(fr$resid, unname(resid(r$fit$object)))
    expect_false(isTRUE(all.equal(fr$fitted, r$standard_data$conc)))
})

test_that('plots are built for all scenarios', {
    for (i in seq_len(nrow(scenarios))) {
        s <- scenarios[i, ]
        r <- calculate(load_sample(s$dataset), s$model, linear = s$linear)
        p <- get_plots(r, xtitle = 'x', ytitle = 'y')
        expect_s3_class(p, 'ggplot')
    }
})

test_that('the background is the mean of the chosen background wells', {
    # standards OD = 0.02 * conc + 0.10 as measured; wash-buffer blanks 0.04 and 0.16
    conc <- c(1, 2, 4, 8, 16)
    make <- function(bg_types, bg_od) {
        data.frame(type = c(rep('standard', 10), bg_types, 'sample'),
                   conc = c(conc, conc, rep(NA, length(bg_types)), NA),
                   dilution = c(rep(NA, 10 + length(bg_types)), 1),
                   OD = c(0.02 * conc + 0.10, 0.02 * conc + 0.10, bg_od, 0.30))
    }
    blank <- calculate(make(c('blank', 'blank'), c(0.04, 0.16)), 'LIN', criteria = accept_any())
    expect_equal(blank$nc_value, 0.10)
    expect_equal(blank$background$roles, 'blank')
    expect_equal(blank$background$n, 2)
    expect_equal(blank$background$sd, stats::sd(c(0.04, 0.16)))
    # the standard of 1 measured at 0.12 is corrected to 0.02; both values are kept
    s1 <- blank$standard_data[blank$standard_data$conc == 1, ]
    expect_equal(s1$OD.raw, c(0.12, 0.12))
    expect_equal(s1$OD, c(0.02, 0.02))
    expect_equal(blank$result$OD, 0.30)
    expect_equal(blank$result$OD.corrected, 0.20)
    expect_equal(blank$result$conc, 10, tolerance = 1e-8)

    # a negative control does not change the result until it is chosen
    with_nc <- make(c('blank', 'blank', 'NC'), c(0.04, 0.16, 0.40))
    plain <- calculate(with_nc, 'LIN', criteria = accept_any())
    expect_equal(plain$nc_value, 0.10)
    expect_equal(plain$result$conc, blank$result$conc)
    expect_equal(plain$background$unused, c(NC = 1))
    both <- calculate(with_nc, 'LIN', background = c('blank', 'NC'))
    expect_equal(both$nc_value, 0.20)
    expect_equal(both$background$n, 3)
    nothing <- calculate(with_nc, 'LIN', background = character(0))
    expect_equal(nothing$nc_value, 0)
    expect_match(message_text(nothing$notes), 'No background is subtracted', all = FALSE)
    expect_error(calculate(with_nc, 'LIN', background = 'buffer'), 'Unknown background roles')

    # without a wash-buffer blank the zero calibrator is the default; negative controls only alone
    expect_equal(default_background(c('standard', 'zero', 'NC')), 'zero')
    expect_equal(default_background(c('standard', 'NC')), 'NC')
    expect_equal(default_background('standard'), character(0))
})

test_that('files of earlier versions with NC wells are analysed visibly', {
    expect_equal(normalize_table(data.frame(type = c('NC', 'nc', 'Blank', 'Negative control', 'zero'), OD = 1))$type,
                 c('NC', 'NC', 'blank', 'NC', 'zero'))
    expect_equal(LinearityApp:::classify_codes(c('NC', 'B', 'S0', 'Z', 'S1')), c('NC', 'blank', 'zero', 'zero', 'standard'))

    # only NC wells (the examples before they were relabelled): they are the background, as before, with a note
    data <- load_sample('bca')
    expect_equal(sum(data$type == 'blank'), 2)
    data$type[data$type == 'blank'] <- 'NC'
    r <- calculate(data, 'LRM')
    expect_equal(r$background$roles, 'NC')
    expect_match(message_text(r$notes), 'its 2 negative control well(s) (NC) are subtracted as background', fixed = TRUE,
                 all = FALSE)

    # the background is the arithmetic mean of its wells, without a comparison with another mean
    odd <- data
    odd$OD[odd$type == 'NC'] <- c(0.02, 0.10)
    changed <- calculate(odd, 'LRM')
    expect_equal(changed$background$value, 0.06)
    expect_null(changed$background$legacy)
    expect_false(any(grepl('geometric mean|differs from that of earlier versions', message_text(changed$notes))))
})

test_that('single background wells are excluded from the background', {
    # blanks 0.075 and 0.175 (one too high) on the BCA example
    data <- load_sample('bca')
    data$OD[data$type == 'blank'] <- c(0.075, 0.175)
    keys <- well_keys(data)[data$type == 'blank']
    both <- calculate(data, 'LRM')
    expect_equal(both$nc_value, 0.125)
    excl <- data.frame(key = keys[2], reason = 'Outlier')
    r <- calculate(data, 'LRM', exclude_background = excl)
    expect_equal(r$nc_value, 0.075)
    bg <- r$background
    expect_equal(c(bg$n, bg$n_roles), c(1, 2))
    expect_equal(LinearityApp:::background_table(bg, 'en')$Used, '1/2')
    # the excluded well is listed in the table of the wells only
    expect_length(LinearityApp:::background_notes(bg, 'en'), 0)
    wells <- LinearityApp:::background_wells_table(bg, 'en')
    expect_equal(wells$Status, c('\u2713', 'excluded: Outlier'))
    expect_true(endsWith(LinearityApp:::background_text(bg, 'en'), paste0('; excluded by the user: ', keys[2], ' (Outlier)')))
    # an excluded background well is not a standard exclusion; with the high blank five low standards
    # fell to OD <= 0 and left the log-log fit, now they are back
    expect_equal(nrow(r$exclusions), 0)
    expect_equal(c(nrow(both$standard_data), nrow(r$standard_data)), c(9, 14))

    # all chosen wells excluded: the background is unavailable (see the test below)
    none <- calculate(data, 'LRM', exclude_background = data.frame(key = keys, reason = 'Outlier'))
    expect_equal(none$background$status, 'unavailable')

    # the plot shows the calibrators as measured from the lowest level, to the right of the blanks
    std <- data[data$type == 'standard', c('conc', 'OD')]
    pts <- LinearityApp:::background_points(bg, std, 'en')
    expect_equal(attr(pts, 'n_roles'), 1)
    expect_equal(attr(pts, 'labels')[1:2], c('Wash-buffer\nblank', 'S7\n0.031'))
    expect_equal(sort(unique(pts$kind)), c('excluded', 'standard', 'used'))
    expect_equal(sum(pts$kind == 'standard'), 14)
    expect_s3_class(LinearityApp:::plot_background(bg, std, 'ru'), 'ggplot')
})

test_that('an unavailable background suspends the verdict and the concentrations', {
    data <- load_sample('bca')
    keys <- well_keys(data)[data$type == 'blank']
    all_out <- data.frame(key = keys, reason = 'Outlier')
    ok <- calculate(data, 'LRM')
    expect_equal(ok$background$status, 'ok')
    expect_true(ok$quality$accepted)

    # every wash-buffer blank excluded: the curve is fitted on the OD as measured for inspection only
    r <- calculate(data, 'LRM', exclude_background = all_out)
    bg <- r$background
    expect_equal(bg$status, 'unavailable')
    expect_true(bg$empty)
    expect_equal(r$nc_value, 0)
    expect_false(r$quality$accepted)
    expect_equal(r$quality$background, 'unavailable')
    # the missing background is the only reason, without the warnings of the uncorrected fit
    expect_equal(vapply(r$quality$reasons, function(m) m$key, ''), 'quality.reason_background')
    expect_length(r$quality$warnings, 0)
    # the notes of the uncorrected fit are left out
    expect_equal(vapply(r$notes, function(m) m$key, ''), 'quality.reason_background')
    # no concentration for samples and quality controls
    expect_true(all(is.na(r$result$conc)))
    expect_true(all(is.na(r$result$conc.lower)))
    expect_true(all(is.na(r$result$OD.corrected)))
    expect_true(all(r$result$flag == FLAGS$no_background))
    expect_equal(unname(translate_flags(FLAGS$no_background, 'ru')), 'Фон недоступен')
    # zero for samples below the blank does not apply either
    expect_true(all(is.na(calculate(data, 'LRM', exclude_background = all_out, substitution = 'fixed')$result$conc)))
    # the verdict says so instead of accepting or rejecting the calibration
    html <- as.character(LinearityApp:::verdict_ui(r, 'en'))
    expect_match(html, 'Background unavailable — no usable wells of the selected role', fixed = TRUE)
    expect_false(grepl('Calibration accepted', html, fixed = TRUE))
    expect_equal(LinearityApp:::quality_summary(r, 'en')$title,
                 'Background unavailable — no usable wells of the selected role')
    # the background table and the report show no value subtracted
    expect_equal(LinearityApp:::background_table(bg, 'en')$Subtracted, '—')
    expect_match(LinearityApp:::background_text(bg, 'en'), '^unavailable')
    expect_equal(LinearityApp:::background_wells_table(bg, 'en')$Deviation, c('', ''))

    # subtraction chosen without a role ticked: unavailable too
    no_role <- calculate(data, 'LRM', background = character(0), subtract_background = TRUE)
    expect_equal(no_role$background$status, 'unavailable')
    expect_true(all(is.na(no_role$result$conc)))

    # restoring a well brings the background back
    one <- calculate(data, 'LRM', exclude_background = all_out[1, ])
    expect_equal(one$background$status, 'ok')
    expect_false(any(is.na(one$result$conc[one$result$flag == FLAGS$ok])))

    # the explicit choice of no subtraction is calculated, with a note, even if the wells are excluded
    none <- calculate(data, 'LRM', subtract_background = FALSE, exclude_background = all_out,
                      criteria = accept_any())
    expect_equal(none$background$status, 'none')
    expect_equal(none$nc_value, 0)
    expect_equal(none$background$roles, character(0))
    expect_equal(none$background$n, 0)
    expect_true(any(!is.na(none$result$conc)))
    expect_false(any(none$result$flag == FLAGS$no_background))
    expect_false('quality.reason_background' %in% vapply(none$quality$reasons, function(m) m$key, ''))
    expect_match(message_text(none$notes), '“No background subtraction” is chosen', fixed = TRUE, all = FALSE)
    expect_equal(LinearityApp:::background_text(none$background, 'en'), 'no background subtraction')
    # a plate without background wells is calculated without a correction by default
    bare <- calculate(data[data$type != 'blank', ], 'LRM')
    expect_equal(bare$background$status, 'none')
    expect_match(message_text(bare$notes), 'the plate has no background wells', fixed = TRUE, all = FALSE)

    # exports wait for the units first, then for the background
    expect_equal(LinearityApp:::export_lock(FALSE, 'unavailable'), 'units')
    expect_equal(LinearityApp:::export_lock(TRUE, 'unavailable'), 'background')
    expect_null(LinearityApp:::export_lock(TRUE, 'none'))
    # the analyte comes first, as its step
    expect_equal(LinearityApp:::export_lock(FALSE, 'unavailable', analyte_ok = FALSE), 'analyte')
    expect_null(LinearityApp:::export_lock(TRUE, 'none', analyte_ok = TRUE))
    expect_match(as.character(LinearityApp:::background_modal('ru')), 'Без вычитания фона', fixed = TRUE)
})

test_that('the blanks are compared with the net signal of the lowest calibrator, for two reasons', {
    data <- load_sample('bca')
    keys <- well_keys(data)[data$type == 'blank']
    s7 <- mean(data$OD[data$type == 'standard' & data$conc == 0.031])
    # the blanks of the example agree well: no warning
    ok <- calculate(data, 'LRM')
    expect_equal(ok$background$scatter$direction, 'increasing')
    expect_false(ok$background$scatter$warn)
    expect_null(ok$background$scatter$reason)
    expect_false(any(grepl('lowest calibrator', message_text(ok$notes), fixed = TRUE)))

    # blanks 0.06 and 0.09: a range of 0.03 OD above the net signal of S7 (0.031), about 0.0135 OD
    data$OD[data$type == 'blank'] <- c(0.06, 0.09)
    r <- calculate(data, 'LRM')
    sc <- r$background$scatter
    expect_equal(sc$range, 0.03)
    expect_equal(c(sc$conc, sc$level), c('0.031', 'S7'))
    expect_equal(sc$signal, s7 - 0.075)
    expect_gt(sc$signal, 0)
    expect_equal(sc$reason, 'range_exceeds_signal')
    expect_match(message_text(r$notes, 'en'),
                 sprintf('Blank OD range (0.0300 OD, maximum minus minimum) exceeds the net signal of the lowest calibrator S7 (0.031): %.4f OD above the background.',
                         s7 - 0.075), fixed = TRUE, all = FALSE)
    expect_match(message_text(r$notes, 'ru'), 'Размах OD бланков (0.0300 OD', fixed = TRUE, all = FALSE)
    # no conclusion about the LLOQ
    expect_false(any(grepl('LLOQ', message_text(r$notes), fixed = TRUE)))

    # blanks 0.075 and 0.175: S7 (about 0.0885) is below their mean, whatever their range
    data$OD[data$type == 'blank'] <- c(0.075, 0.175)
    low <- calculate(data, 'LRM')$background$scatter
    expect_equal(low$reason, 'signal_at_background')
    # two identical blanks above S7: the same reason, not a scatter
    data$OD[data$type == 'blank'] <- c(0.1, 0.1)
    same <- calculate(data, 'LRM')
    expect_equal(same$background$scatter$range, 0)
    expect_equal(same$background$scatter$reason, 'signal_at_background')
    notes <- message_text(same$notes, 'en')
    expect_match(notes, sprintf('Mean signal of the lowest calibrator S7 (0.031) is at or below the selected background: %.4f OD after subtraction.',
                                s7 - 0.1), fixed = TRUE, all = FALSE)
    expect_false(any(grepl('Blank OD range', notes, fixed = TRUE)))

    # a single background well: no range, but the signal is still compared with it
    one <- calculate(data, 'LRM', exclude_background = data.frame(key = keys[2], reason = 'Outlier'))
    expect_true(is.na(one$background$scatter$range))
    expect_equal(one$background$scatter$reason, 'signal_at_background')
    data$OD[data$type == 'blank'] <- c(0.05, 0.2)
    single <- calculate(data, 'LRM', exclude_background = data.frame(key = keys[2], reason = 'Outlier'))
    expect_null(single$background$scatter$reason)

    # a decreasing calibration: the table and the plot stay, nothing is concluded
    conc <- c(1, 2, 4, 8, 16)
    dec <- data.frame(type = c(rep('standard', 10), 'blank', 'blank', 'sample'),
                      conc = c(conc, conc, NA, NA, NA), dilution = c(rep(NA, 12), 1),
                      OD = c(rep(1.1 - 0.05 * conc, 2), 0.05, 0.35, 0.5))
    d <- calculate(dec, 'LIN')
    expect_equal(d$background$scatter$direction, 'decreasing')
    expect_false(d$background$scatter$warn)
    expect_false(any(grepl('lowest calibrator', message_text(d$notes), fixed = TRUE)))
    expect_equal(nrow(LinearityApp:::background_wells_table(d$background, 'en')), 2)
    expect_s3_class(LinearityApp:::plot_background(d$background, dec[dec$type == 'standard', c('conc', 'OD')]),
                    'ggplot')

    # saturation and a signal at the background level are no reasons for a background well
    expect_equal(LinearityApp:::background_exclusion_reasons(), c('outlier', 'pipetting', 'bubble'))
})

test_that('the background correction is shown and reported', {
    data <- synthetic_data(function(x) 0.1 * x)
    data <- rbind(data, data.frame(sample.name = NA, sample.date = NA, type = 'NC', dilution = NA, conc = NA,
                                   OD = 0.3))
    r <- calculate(data, 'LIN')
    tab <- LinearityApp:::background_table(r$background, 'en')
    expect_equal(names(tab), c('Background wells', 'Used', 'Mean OD', 'SD', 'Subtracted'))
    expect_equal(unlist(tab[1, ], use.names = FALSE), c('Wash-buffer blank', '2/2', '0.0500', '0.0000', '0.0500'))
    expect_equal(LinearityApp:::background_notes(r$background, 'en'), 'Not used: Negative control (1 well(s)).')
    expect_equal(LinearityApp:::background_text(r$background, 'en'),
                 'Wash-buffer blank, wells used 2/2, mean OD 0.0500, SD 0.0000; subtracted 0.0500')
    wells <- LinearityApp:::background_wells_table(r$background, 'en')
    expect_equal(names(wells), c('Role', 'Position', 'OD', 'Deviation', 'Status'))
    expect_equal(wells$Role, c('Wash-buffer blank', 'Wash-buffer blank', 'Negative control'))
    expect_equal(wells$Status, c('\u2713', '\u2713', '\u2014'))
    expect_equal(wells$Deviation, c('+0.0000', '+0.0000', '+0.2500'))
    expect_s3_class(LinearityApp:::plot_background(r$background, lang = 'en'), 'ggplot')
    expect_null(LinearityApp:::background_wells_table(list(wells = r$background$wells[0, ]), 'en'))
    pts <- LinearityApp:::standard_points_table(r, 'en')
    expect_equal(pts[['OD as measured']][1], sprintf('%.4f', 0.1 * 32 + 0.05))
    expect_equal(pts[['Corrected OD']][1], sprintf('%.4f', 0.1 * 32))
    # the detailed report: its own section, before the standard curve
    blocks <- LinearityApp:::report_blocks('detailed', date = '2026-11-20', title = 't', method = 'm',
                                           background = r$background,
                                           diagnostics = LinearityApp:::report_run_diagnostics(r),
                                           model_table = get_coef_ci(r$fit), result_table = r$result)
    texts <- vapply(blocks, function(b) if (is.null(b$text)) '' else b$text, '')
    expect_lt(which(texts == 'Background'), which(texts == 'Standard curve'))
    values <- report_values(blocks)
    expect_equal(unname(values[c('Type: ', 'Wells used: ', 'Mean OD (±SD): ')]),
                 c('Wash-buffer blank', '2/2', '0.0500 (±0.0000)'))
    expect_false('Excluded wells: ' %in% names(values))
    # the short report: one row of its first page
    short <- LinearityApp:::report_blocks('short', date = '2026-11-20', title = 't', method = 'm',
                                          background = r$background, diagnostics = LinearityApp:::report_run_diagnostics(r),
                                          model_table = get_coef_ci(r$fit), result_table = r$result)
    rows <- Filter(function(b) isTRUE(b$status), short)[[1]]$items
    expect_equal(rows[[2]]$label, 'Background')
    expect_equal(rows[[2]]$value, 'Subtracted: 0.0500 OD (SD 0.0000) · Wash-buffer blank (2/2 wells)')
    # the wells excluded by the user: only their positions in the short report, with the reasons in the detailed one
    key <- r$background$wells$key[1]
    ex <- calculate(data, 'LIN', exclude_background = data.frame(key = key, reason = 'Outlier'))
    excluded <- function(type) {
        b <- LinearityApp:::background_lines(ex$background, 'en', reasons = type == 'detailed')
        Filter(function(x) identical(x$label, 'Excluded wells: '), b)[[1]]$value
    }
    expect_equal(excluded('short'), key)
    expect_equal(excluded('detailed'), paste0(key, ' (Outlier)'))
    none <- calculate(data, 'LIN', subtract_background = FALSE)
    expect_equal(LinearityApp:::background_lines(none$background, 'en')[[1]]$value, 'no background subtraction')
})

test_that('residuals are plotted against the concentrations of the standard curve', {
    r <- calculate(load_sample('bca'), 'QRM')
    curve <- LinearityApp:::plot_standard_curve(r, xtitle = 'Conc')
    resid <- LinearityApp:::plot_fitted_resid(r, xtitle = 'Conc')
    expect_equal(resid$labels$x, 'Conc')
    expect_equal(rlang::as_label(resid$mapping$x), 'conc')
    breaks <- function(p) ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x$breaks
    expect_equal(breaks(resid), breaks(curve))
})

test_that('samples outside the range can be extrapolated and below-blank samples set to zero', {
    data <- load_sample('griess')
    plain <- calculate(data, 'LRM')
    expect_true(all(is.na(plain$result$conc[plain$result$flag != 'OK'])))

    below <- calculate(data, 'LRM', extrapolate = 'below')
    low <- below$result$flag == '< LLOQ'
    expect_true(all(is.na(below$result$conc[low])))
    expect_true(all(below$result$conc.est[low] > 0))
    expect_true(all(below$result$conc.est[low] < min(below$standard_data$conc)))
    expect_true(all(below$result$conc.lower[low] < below$result$conc.upper[low]))
    expect_equal(below$result$flag, plain$result$flag)       # flags are kept

    # exploratory values do not make a well quantified
    expect_match(message_text(plain$notes), '8 of 12 sample wells', fixed = TRUE, all = FALSE)
    expect_match(message_text(below$notes), '8 of 12 sample wells', fixed = TRUE, all = FALSE)

    zero <- calculate(data, 'LRM', substitution = 'fixed')
    expect_equal(unique(zero$result$conc.est[zero$result$flag == 'OD <= blank']), 0)
    expect_true(all(is.na(zero$result$conc.est[zero$result$flag == '< LLOQ'])))
    expect_equal(zero$result$conc, plain$result$conc)

    # above the ULOQ: the top standards are excluded so that samples exceed the range
    bca <- check_assay(read_assay(sample_path('bca_plate.xlsx')))
    keys <- well_keys(bca)
    top <- data.frame(key = keys[bca$type == 'standard' & bca$conc >= 0.5], reason = 'test')
    r_plain <- calculate(bca, 'LRM', exclude = top, criteria = accept_any())
    r_above <- calculate(bca, 'LRM', exclude = top, extrapolate = 'above', criteria = accept_any())
    high <- r_plain$result$flag == '> ULOQ'
    expect_true(any(high))
    expect_true(all(is.na(r_plain$result$conc[high])))
    expect_true(all(r_above$result$conc.est[high] > 0.25 * r_above$result$dilution[high]))
})

test_that('a substituted value has no interval, also when extrapolation is on', {
    v <- LinearityApp:::well_values(conc = c(10, 1e-15, 0.5), lower = c(9, 1e-17, 0.4), upper = c(11, 1e-13, 0.6),
                                    flag = c('OK', '< LLOQ', '< LLOQ'), at_blank = c(FALSE, TRUE, FALSE),
                                    extrapolate = 'below', substitute = 0)
    expect_equal(v$conc, c(10, NA, NA))
    expect_equal(v$conc.est, c(10, 0, 0.5))
    expect_equal(v$conc.lower, c(9, NA, 0.4))
    expect_equal(v$conc.upper, c(11, NA, 0.6))
    expect_equal(v$value.source, c('Interpolated', 'Substituted', 'Extrapolated'))
    # a value other than zero is multiplied by the dilution factor
    v <- LinearityApp:::well_values(conc = c(10, 1e-15, 0.5), lower = c(9, 1e-17, 0.4), upper = c(11, 1e-13, 0.6),
                                    flag = c('OK', '< LLOQ', '< LLOQ'), at_blank = c(FALSE, TRUE, FALSE),
                                    substitute = 0.05, dilution = c(1, 4, 4))
    expect_equal(v$conc.est, c(10, 0.2, NA))
    # with a LOD the substitution follows it, and the extrapolation stops at it
    v <- LinearityApp:::well_values(conc = c(10, 1e-15, 0.5, 2), lower = NA, upper = NA,
                                    flag = c('OK', '< LLOQ', '< LLOQ', '< LLOQ'),
                                    at_blank = c(FALSE, TRUE, FALSE, FALSE), extrapolate = 'below',
                                    substitute = 0.1, below_lod = c(FALSE, TRUE, TRUE, FALSE))
    expect_equal(v$conc.est, c(10, 0.1, 0.1, 2))
    expect_equal(v$value.source, c('Interpolated', 'Substituted', 'Substituted', 'Extrapolated'))
    # without a substitution the wells below the LOD get no value
    v <- LinearityApp:::well_values(conc = c(10, 0.5, 2), lower = NA, upper = NA,
                                    flag = c('OK', '< LLOQ', '< LLOQ'), at_blank = FALSE, extrapolate = 'below',
                                    below_lod = c(FALSE, TRUE, FALSE))
    expect_equal(v$conc.est, c(10, NA, 2))
    expect_equal(v$value.source, c('Interpolated', 'No estimate', 'Extrapolated'))
})

# Standards OD = 0.02 conc (LLOQ 1), blanks and samples given as net signals at a dilution of 2
lod_data <- function(sample_net, blanks = c(0.05, 0.05), slope = 0.02) {
    conc <- c(1, 2, 4, 8, 16)
    od <- if (slope > 0) slope * conc else 0.5 + slope * conc
    rbind(data.frame(sample.name = NA, type = 'standard', dilution = NA, conc = rep(conc, 2), OD = rep(od, 2) + 0.05),
          data.frame(sample.name = NA, type = 'blank', dilution = NA, conc = NA, OD = blanks),
          data.frame(sample.name = paste0('S', seq_along(sample_net)), type = 'sample', dilution = 2, conc = NA,
                     OD = sample_net + 0.05))
}

test_that('an entered LOD stops the extrapolation and sets the substituted value', {
    data <- lod_data(c(0.1, 0.01, 0.002, -0.003))
    r <- calculate(data, 'LIN', criteria = accept_any(), extrapolate = 'below', lod = 0.25,
                   substitution = 'lod_sqrt2')
    expect_equal(r$lod$status, 'ok')
    expect_equal(r$lod$source, 'manual')
    expect_equal(r$lod$od, 0.005, tolerance = 1e-8)
    # within the range, between the LOD and the LLOQ, below the LOD and at the background
    expect_equal(r$result$value.source, c('Interpolated', 'Extrapolated', 'Substituted', 'Substituted'))
    expect_equal(r$result$conc.est, c(10, 1, rep(2 * 0.25 / sqrt(2), 2)), tolerance = 1e-6)
    expect_equal(r$result$conc, c(10, NA, NA, NA), tolerance = 1e-6)
    expect_equal(r$result$flag, calculate(data, 'LIN', criteria = accept_any())$result$flag)
    expect_equal(r$substitution, list(method = 'lod_sqrt2', value = 0.25 / sqrt(2)))
    half <- calculate(data, 'LIN', criteria = accept_any(), lod = 0.25, substitution = 'lod_half')
    expect_equal(half$result$conc.est, c(10, NA, 0.25, 0.25), tolerance = 1e-6)

    # a LOD that is not below the lowest calibrator is not used, nor the values from it
    high <- calculate(data, 'LIN', criteria = accept_any(), extrapolate = 'below', lod = 1, substitution = 'lod_half')
    expect_equal(high$lod$status, 'above_lloq')
    keys <- vapply(high$notes, function(m) m$key, '')
    expect_true(all(c('note.lod_above_lloq', 'note.substitution_no_lod') %in% keys))
    expect_equal(high$substitution$method, 'none')
    expect_equal(high$result$value.source, c('Interpolated', 'Extrapolated', 'Extrapolated', 'Extrapolated'))
    expect_error(calculate(data, 'LIN', lod = -1), class = 'lin_error')
    expect_error(calculate(data, 'LIN', substitution = 'half'), class = 'lin_error')
    expect_error(calculate(data, 'LIN', substitution = 'fixed', fixed_value = NA), class = 'lin_error')
})

test_that('the experimental LOD is 3 SD of at least three background wells', {
    data <- lod_data(c(0.1, 0.01, 0.002), blanks = c(0.049, 0.05, 0.051))
    r <- calculate(data, 'LIN', criteria = accept_any(), extrapolate = 'below', lod = 'blank',
                   substitution = 'lod_half')
    expect_equal(r$lod$status, 'ok')
    expect_equal(r$lod$n, 3)
    expect_equal(r$lod$od, 0.003, tolerance = 1e-8)
    expect_equal(r$lod$value, 0.15, tolerance = 1e-6)
    expect_equal(r$result$value.source, c('Interpolated', 'Extrapolated', 'Substituted'))
    expect_equal(r$result$conc.est[3], 2 * 0.075, tolerance = 1e-6)
    expect_match(LinearityApp:::lod_text(r$lod, 'en'), 'experimental: 3 SD of 3 background wells', fixed = TRUE)
    expect_match(LinearityApp:::lod_text(r$lod, 'ru'), 'экспериментальный', fixed = TRUE)

    # two wells are too few; without a background there is none
    few <- calculate(lod_data(c(0.1, 0.002)), 'LIN', criteria = accept_any(), lod = 'blank', substitution = 'lod_half')
    expect_equal(few$lod$status, 'few_blanks')
    expect_equal(few$substitution$method, 'none')
    expect_match(message_text(few$notes), '2 background well(s), at least 3 needed', fixed = TRUE, all = FALSE)
    none <- calculate(data, 'LIN', criteria = accept_any(), lod = 'blank', substitution = 'lod_half',
                     subtract_background = FALSE)
    expect_equal(none$lod$status, 'no_background')
    # on a decreasing curve a weak signal is a high concentration: no LOD, no substitution
    down <- calculate(lod_data(c(0.3, 0.002), slope = -0.02), 'LIN', criteria = accept_any(), lod = 0.25,
                      substitution = 'lod_half')
    expect_equal(down$lod$status, 'decreasing')
    expect_equal(down$substitution$method, 'none')
    expect_false('Substituted' %in% down$result$value.source)
})

test_that('a substituted value is checked against the range and the extrapolated values', {
    data <- lod_data(c(0.1, 0.01, -0.003))
    keys <- function(r) vapply(r$notes, function(m) m$key, '')
    # the fixed value goes to the well at the background only, times the dilution; a LOD is not used
    r <- calculate(data, 'LIN', criteria = accept_any(), extrapolate = 'below', substitution = 'fixed',
                   fixed_value = 0.6, lod = 0.25)
    expect_null(r$lod)
    expect_equal(r$result$value.source, c('Interpolated', 'Extrapolated', 'Substituted'))
    expect_equal(r$result$conc.est[3], 1.2)
    # below the lowest calibrator (1), but not below the extrapolated value 0.5 (in the well)
    expect_false('note.substitution_lloq' %in% keys(r))
    order <- Find(function(m) m$key == 'note.substitution_order', r$notes)
    expect_equal(order$params$lowest, 0.5)
    expect_equal(order$params$well, 'row 15')
    # not below the lowest calibrator either
    high <- calculate(data, 'LIN', criteria = accept_any(), extrapolate = 'below', substitution = 'fixed',
                      fixed_value = 1)
    expect_true(all(c('note.substitution_lloq', 'note.substitution_order') %in% keys(high)))
    expect_match(message_text(high$notes, 'en'), 'not below the lowest calibrator of the range, 1',
                 fixed = TRUE, all = FALSE)
    # zero passes both checks; without extrapolation there is nothing to compare with
    ok <- calculate(data, 'LIN', criteria = accept_any(), extrapolate = 'below', substitution = 'fixed')
    expect_false(any(c('note.substitution_lloq', 'note.substitution_order') %in% keys(ok)))
    alone <- calculate(data, 'LIN', criteria = accept_any(), substitution = 'fixed', fixed_value = 0.6)
    expect_false('note.substitution_order' %in% keys(alone))
})

test_that('the warning on the wells without a concentration tells what they got in C.est', {
    data <- lod_data(c(0.1, 0.01, 0.002, -0.003))
    note <- function(lang = 'en', ...) {
        r <- calculate(data, 'LIN', criteria = accept_any(), ...)
        message_text(Filter(function(m) m$key == 'note.not_quantified', r$notes), lang)
    }
    head <- '3 of 4 sample wells have no concentration within the accepted range: Below (3).'
    # without the exploration, or without exploratory values, the warning speaks of C only
    expect_equal(note(explore = FALSE, extrapolate = 'below'), head)
    expect_equal(note(), head)
    # the wells keep their count: the values in C.est are not a concentration within the range
    expect_equal(note(extrapolate = 'below'), paste(head, 'In C.est: extrapolated (3).'))
    expect_equal(note(extrapolate = 'below', lod = 0.25, substitution = 'lod_sqrt2'),
                 paste(head, 'In C.est: extrapolated (1), substituted (2).'))
    expect_equal(note(substitution = 'fixed'), paste(head, 'In C.est: substituted (1); without a value: Below (2).'))
    expect_match(note('ru', substitution = 'fixed'), 'В C.est: подставлены (1); без значения:', fixed = TRUE)
})

test_that('without the exploration mode only the values of the sample result are kept', {
    data <- lod_data(c(0.1, 0.01, -0.003))
    r <- calculate(data, 'LIN', criteria = accept_any(), explore = FALSE, extrapolate = 'below', lod = 0.25,
                   substitution = 'lod_half')
    expect_false(r$explore)
    expect_false('conc.est' %in% names(r$result))
    expect_null(r$lod)
    expect_equal(r$substitution$method, 'none')
    expect_equal(r$result$value.source, c('Interpolated', 'No estimate', 'No estimate'))
    expect_true(all(is.na(r$result$conc.lower[2:3])))
    expect_null(LinearityApp:::exploration_lines(r, 'en'))
    expect_null(assess_estimates(r$result))
    # with it the report gives a line for the extrapolation, the non-detects, the LOD and their value
    on <- calculate(data, 'LIN', criteria = accept_any(), extrapolate = 'below', lod = 0.25, substitution = 'lod_half')
    blocks <- LinearityApp:::report_blocks('short', date = '2026-11-30', title = 't', method = 'm',
                                           exploration = LinearityApp:::exploration_lines(on, 'en', 'nM'),
                                           diagnostics = LinearityApp:::report_run_diagnostics(on),
                                           model_table = get_coef_ci(on$fit), result_table = on$result)
    values <- report_values(blocks)
    expect_equal(values[['Extrapolation (C.est): ']], 'below the lowest calibrator')
    expect_equal(values[['Non-detects: ']], 'below the LOD')
    expect_match(values[['LOD: ']], '0.25 nM in the well (known); signal', fixed = TRUE)
    expect_equal(values[['Value of non-detects: ']], 'LOD/2 = 0.125 nM in the well')
    # a fixed value: the non-detects are the wells at the background, without a LOD
    fixed <- calculate(data, 'LIN', criteria = accept_any(), substitution = 'fixed', fixed_value = 0.1)
    values <- report_values(LinearityApp:::exploration_lines(fixed, 'en'))
    expect_equal(names(values), c('Extrapolation (C.est): ', 'Non-detects: ', 'Value of non-detects: '))
    expect_equal(unname(values), c('none', 'OD <= blank', 'Fixed value = 0.1 in the well'))
    # a LOD that cannot be used says why, and the non-detects get no value
    none <- calculate(data, 'LIN', criteria = accept_any(), lod = 'blank', substitution = 'lod_sqrt2',
                      subtract_background = FALSE)
    values <- report_values(LinearityApp:::exploration_lines(none, 'ru'))
    expect_equal(values[[tr('report.nondetects', 'ru')]], tr('report.nd_none', 'ru'))
    expect_equal(values[[tr('report.lod', 'ru')]], tr(paste0('results.lod_status_', none$lod$status), 'ru', n = none$lod$n))
    expect_false(tr('report.nd_value', 'ru') %in% names(values))
})

test_that('a rejected calibration gives exploratory values and no accepted range', {
    v <- LinearityApp:::well_values(conc = c(10, 0.5, NA), lower = c(9, 0.4, NA), upper = c(11, 0.6, NA),
                                    flag = c('OK', '< LLOQ', 'Missing OD'), at_blank = FALSE, accepted = FALSE)
    expect_true(all(is.na(v$conc)))
    expect_equal(v$conc.est, c(10, NA, NA))
    expect_equal(v$flag, c('Range not accepted', 'Range not accepted', 'Missing OD'))
    expect_equal(v$value.source, c('Interpolated', 'No estimate', 'No estimate'))
})

test_that('sample and QC results show the OD as measured, before the blank is subtracted', {
    data <- load_sample('griess')
    r <- calculate(data, 'LRM')
    expect_equal(r$result$OD, data$OD[data$type == 'sample'])
    expect_gt(r$nc_value, 0)
    # both at full precision: a signal just above the background stays positive
    expect_equal(r$result$OD.corrected, r$result$OD - r$nc_value)
    data$OD[data$type == 'sample'][1] <- r$nc_value + 4e-5
    expect_equal(calculate(data, 'LRM')$result$OD.corrected[1], 4e-5, tolerance = 1e-9)
    expect_false('.od_raw' %in% c(names(r$result), names(r$standard_data)))
})

test_that('axis breaks of replicated standards are not repeated', {
    breaks <- LinearityApp:::design_x_scale(c(1, 1, 2, 2, 4, 4, NA))
    expect_equal(breaks, c(1, 2, 4))
    expect_equal(LinearityApp:::design_x_scale(c(5, 5)), 5)

    r <- calculate(load_sample('bca'), '4PL')
    axis <- LinearityApp:::conc_axis(r)
    expect_false(anyDuplicated(axis$breaks) > 0)
})

test_that('an interval wider than the range of the standards is not shown', {
    wide <- LinearityApp:::wide_interval
    expect_equal(wide(c(1, 1, NA, 0), c(99, 101, NA, Inf), c(0, 1, 10, 100)), c(FALSE, TRUE, FALSE, TRUE))

    # near the plateau of the curve the OD hardly depends on the concentration
    f <- function(x) 0.05 + 2 / (1 + (8 / x)^1.5)
    set.seed(3)
    data <- synthetic_data(f, conc = c(1, 2, 4, 8, 16, 32, 64), sample_od = c(f(8), 2.03))
    std <- data$type == 'standard'
    data$OD[std] <- data$OD[std] * exp(stats::rnorm(sum(std), 0, 0.03))
    r <- calculate(data, '4PL', weights = '1/y2', criteria = accept_any(), extrapolate = 'above')
    expect_false(anyNA(r$result$conc.est))
    expect_equal(is.na(r$result$conc.lower), c(FALSE, TRUE))
    expect_equal(is.na(r$result$conc.upper), c(FALSE, TRUE))
    expect_false('.wide' %in% names(r$result))
    expect_match(message_text(r$notes), 'not shown for 1 sample well\\(s\\).*64-fold', all = FALSE)
    # without a value (no extrapolation) there is nothing to report
    r <- calculate(data, '4PL', weights = '1/y2', criteria = accept_any(), explore = FALSE)
    expect_false(any(vapply(r$notes, function(m) m$key == 'note.wide_interval', TRUE)))
})

test_that('the log-log quadratic of the demonstration has usable intervals with 1/y2', {
    demo <- read_analysis(system.file('examples', 'demo_elisa.json', package = 'LinearityApp', mustWork = TRUE))
    demo$curve$model <- 'QRM'
    # with the level S8, whose replicates disagree, in the fit
    demo$curve$exclusions <- demo$curve$exclusions[demo$curve$exclusions$key == 'C2', ]
    demo$options[c('explore', 'above', 'below')] <- TRUE
    r <- LinearityApp:::analysis_result(demo)$result
    shown <- !is.na(r$conc.lower)
    expect_gt(sum(shown), 35)
    expect_true(all(r$conc.lower[shown] > 1))
    a4 <- r[r$well == 'A4', ]
    expect_true(a4$conc.lower > 200 && a4$conc.upper < 2000)
})

linear_7 <- c(1, 2, 4, 8, 16, 32, 64)

# Synthetic run: OD = 0.02 * conc, NC = 0.05; `bias` multiplies the ODs of
# selected standard levels; samples given as data.frame(name, dilution, od)
run_data <- function(bias = c(), samples = data.frame(name = 'A', dilution = 1, od = 0.4),
                     qc = NULL, nc = 0.05) {
    od_std <- 0.02 * linear_7
    if (length(bias) > 0) od_std[as.integer(names(bias))] <- od_std[as.integer(names(bias))] * bias
    rows <- rbind(
        data.frame(type = 'standard', sample.name = NA, dilution = NA, conc = rep(linear_7, 2),
                   OD = rep(od_std, 2) + nc),
        data.frame(type = 'blank', sample.name = NA, dilution = NA, conc = NA, OD = c(nc, nc)),
        data.frame(type = 'sample', sample.name = samples$name, dilution = samples$dilution, conc = NA,
                   OD = samples$od + nc)
    )
    if (!is.null(qc)) {
        rows <- rbind(rows, data.frame(type = 'QC', sample.name = qc$id, dilution = 1, conc = qc$nominal,
                                       OD = qc$od + nc))
        rows$id <- ifelse(rows$type == 'QC', rows$sample.name, NA)
    }
    check_assay(normalize_table(rows))
}

test_that('criteria have ICH M10 defaults and are validated', {
    cr <- qc_criteria()
    expect_s3_class(cr, 'lin_criteria')
    expect_equal(c(cr$std_bias, cr$std_bias_edge, cr$cv, cr$min_levels), c(20, 25, 20, 6))
    expect_error(qc_criteria(cv = -1), 'Invalid acceptance criteria: cv')
    expect_error(qc_criteria(range = 'some'), 'range')
    expect_equal(c(cr$sample_cv, cr$sample_cv_edge), c(20, 25))
    expect_equal(qc_criteria(cv = 15)$sample_cv, 15)
    expect_equal(qc_criteria(cv = 15, sample_cv = 30)$sample_cv, 30)
})

test_that('standard levels are accepted with tighter limits inside the range', {
    fit <- calculate(run_data(), 'LRM', linear = TRUE)$fit
    st <- assess_standards(fit)
    expect_equal(nrow(st), 7)
    expect_true(all(st$pass))
    expect_equal(st$bias.limit, c(25, rep(20, 5), 25))

    # level 4 (conc 8) reads 40 % high: fails; the curve (log-log) still accepts 6 of 7
    r <- calculate(run_data(bias = c('4' = 1.4)), 'LRM')
    st <- r$quality$standards
    expect_false(st$pass[st$conc == 8])
    expect_equal(r$quality$calibration$n_pass, 6)
    expect_true(r$quality$accepted)
    expect_equal(r$calibration_range, c(1, 64))   # an interior level does not change the range
})

test_that('all standard levels of the run count for the acceptance of the calibration', {
    data <- run_data()
    keys <- calculate(data, 'LRM')$standard_data
    keys <- keys[order(keys$conc), ]
    exclude <- function(k) data.frame(key = k, reason = 'test')

    # 10 of 14 points excluded: 4 levels with one point each remain of 7
    first <- keys$.key[!duplicated(keys$conc)]
    kept <- first[c(1, 3, 5, 7)]
    r <- calculate(data, 'LRM', exclude = exclude(setdiff(keys$.key, kept)))
    cal <- r$quality$calibration
    expect_equal(c(cal$n_levels, cal$n_pass, cal$n_needed), c(7, 4, 6))
    expect_false(cal$accepted)
    expect_equal(cal$status, 'rejected')
    st <- r$quality$standards
    expect_equal(st$n, c(1, 0, 1, 0, 1, 0, 1))
    expect_false(any(st$pass[st$n == 0]))
    # duplicates left with one well are accepted by their bias, not as plain passes
    expect_equal(st$status, rep(c('pass_no_cv', 'no_points'), length.out = 7))
    tab <- quality_tables(r$quality, 'en')$standards
    empty <- quality_tables(r$quality, 'en')$wells$Fitted == 0
    expect_equal(sum(empty), 3)
    expect_equal(tab[['Bias, %']][empty], rep('—', 3))
    expect_equal(tab[['CV of back-calculated, %']][empty], rep('—', 3))
    html <- as.character(LinearityApp:::verdict_ui(r, 'en'))
    expect_match(html, 'Calibration rejected · 4 of 7 levels passed (6 required)', fixed = TRUE)
    # a level without wells in the fit says which wells were lost
    expect_match(html, 'has no wells in the fit (', fixed = TRUE)

    # fewer levels than the minimum: not accepted even if all of them pass
    few <- calculate(data, 'LRM', criteria = qc_criteria(min_levels = 8))
    expect_true(all(few$quality$standards$pass))
    expect_false(few$quality$calibration$accepted)
})

test_that('a calibration without replicates is accepted with the CV not assessed', {
    data <- run_data()
    keys <- calculate(data, 'LRM')$standard_data
    single <- keys$.key[duplicated(keys$conc)]
    r <- calculate(data, 'LRM', exclude = data.frame(key = single, reason = 'test'))
    cal <- r$quality$calibration
    expect_true(cal$accepted)
    expect_equal(c(cal$n_no_cv, cal$n_cv, cal$status), c('7', '0', 'accepted_no_cv'))
    expect_true(r$quality$accepted)
    expect_match(message_text(r$quality$warnings), 'checked for only 0 accepted levels (6 required)',
                 fixed = TRUE, all = FALSE)
    for (lang in supported_languages()) {
        html <- as.character(LinearityApp:::verdict_ui(r, lang))
        expect_match(html, 'alert-warning', fixed = TRUE)
        expect_match(html, tr('verdict.title_no_cv', lang, levels = paste0('S', 1:7)), fixed = TRUE)
    }
    # with replicates the status is a plain acceptance
    expect_equal(calculate(data, 'LRM')$quality$calibration$status, 'accepted')

    # levels without replicates do not matter while enough levels have a CV:
    # 2 of 7 levels without replicates, 5 with a CV
    cr <- qc_criteria(min_levels = 5, min_fraction = 0.8)
    r5 <- calculate(data, 'LRM', criteria = cr, exclude = data.frame(key = single[1:2], reason = 'test'))
    cal <- r5$quality$calibration
    expect_equal(c(cal$n_pass, cal$n_no_cv, cal$n_cv), c(7, 2, 5))
    expect_equal(cal$status, 'accepted')
    html <- as.character(LinearityApp:::verdict_ui(r5, 'en'))
    expect_match(html, 'alert-success', fixed = TRUE)
    # the levels accepted by their bias alone are named all the same
    expect_length(gregexpr('passed on bias alone under the documented-exclusion rule', html, fixed = TRUE)[[1]], 2)
    expect_false(any(grepl('was checked for only', message_text(r5$quality$warnings), fixed = TRUE)))
    # 3 without replicates, 4 with a CV: accepted with the exception
    r4 <- calculate(data, 'LRM', criteria = cr, exclude = data.frame(key = single[1:3], reason = 'test'))
    expect_equal(r4$quality$calibration$status, 'accepted_no_cv')
    html <- as.character(LinearityApp:::verdict_ui(r4, 'en'))
    expect_match(html, '7 of 7 levels passed (at least 6 required); the CV was measured at 4 of them.', fixed = TRUE)
    # the number of levels with a CV is not a requirement of the acceptance
    expect_false(grepl('CV[^<]*required', html))
})

test_that('failing end levels narrow the quantification range', {
    data <- run_data(bias = c('1' = 2), samples = data.frame(name = c('lo', 'mid'), dilution = 1,
                                                             od = c(0.025, 0.4)))
    r <- calculate(data, 'LRM', linear = TRUE)
    expect_equal(r$calibration_range[1], 2)
    expect_equal(r$standard_range, c(1, 64))
    expect_equal(r$result$flag, c('< LLOQ', 'OK'))
    # the edges found on this plate are not called LLOQ and ULOQ (limits of a method)
    notes <- message_text(r$notes)
    expect_match(notes, 'lowest accepted calibrator 2, highest accepted calibrator 64', fixed = TRUE, all = FALSE)
    expect_false(any(grepl('LLOQ|ULOQ', notes)))
    expect_false(any(grepl('LLOQ|ULOQ|НПКО|ВПКО', c(message_text(r$notes, 'ru'),
                                                     LinearityApp:::quality_summary(r, 'en')$range,
                                                     LinearityApp:::quality_summary(r, 'ru')$range))))
    # R² gives no warning: no criterion of the methods is set on it
    low_r2 <- calculate(load_sample('griess'), 'LRM', subtract_background = FALSE)
    expect_lt(low_r2$quality$curve$r2, 0.99)
    expect_false(any(grepl('R²', message_text(low_r2$quality$warnings), fixed = TRUE)))

    r_all <- calculate(data, 'LRM', linear = TRUE, criteria = qc_criteria(range = 'all'))
    expect_equal(r_all$calibration_range, c(1, 64))
    expect_equal(r_all$result$flag[1], 'OK')
})

test_that('a calibration with too few accepted levels rejects the run', {
    r <- calculate(run_data(bias = c('3' = 1.5, '5' = 0.6)), 'LRM')
    cal <- r$quality$calibration
    expect_equal(cal$n_needed, 6)
    expect_lt(cal$n_pass, 6)
    expect_false(r$quality$accepted)
    expect_match(message_text(r$quality$reasons), 'calibration is not accepted', all = FALSE)

    lenient <- calculate(run_data(bias = c('3' = 1.5, '5' = 0.6)), 'LRM',
                         criteria = qc_criteria(min_levels = 3, min_fraction = 0.5))
    expect_true(lenient$quality$accepted)
})

test_that('replicates are summarised and high CV is flagged', {
    samples <- data.frame(name = c('A', 'A', 'B', 'B'), dilution = 1, od = c(0.40, 0.42, 0.30, 0.60))
    r <- calculate(run_data(samples = samples), 'LRM', linear = TRUE)
    s <- r$quality$samples
    expect_equal(s$sample.name, c('A', 'B'))
    expect_equal(s$n, c(2, 2))
    expect_equal(s$mean, c(20.5, 22.5))
    expect_equal(s$cv[1], 100 * stats::sd(c(20, 21)) / 20.5)
    expect_equal(s$flag, c('OK', 'High CV'))
    expect_match(message_text(r$notes), 'Replicate CV above the limit in 1', all = FALSE)
    expect_equal(translate_flags(s$flag, 'ru')[2], tr('flag.high_cv', 'ru'))
})

test_that('dilution linearity is checked across dilutions of a sample', {
    samples <- data.frame(name = c('A', 'A', 'B', 'B'), dilution = c(2, 4, 2, 4),
                          od = c(0.4, 0.2, 0.4, 0.3))
    r <- calculate(run_data(samples = samples), 'LRM', linear = TRUE)
    d <- r$quality$dilution
    expect_equal(nrow(d), 4)
    expect_equal(d$pass, c(TRUE, TRUE, FALSE, FALSE))
    expect_equal(d$deviation[1:2], c(0, 0))
    # wells behind each mean, also in the table
    expect_equal(d$n, c(1, 1, 1, 1))
    expect_equal(d$n.quantified, c(1, 1, 1, 1))
    # one row per sample: the dilutions measured and compared, the mean over them, the CV between them and the
    # verdict
    tabs <- quality_tables(r$quality, 'en')
    expect_equal(names(tabs$dilution), c('Sample', 'Measured dilutions', 'Compared dilutions', 'Mean over dilutions',
                                         'CV.between', 'Accepted'))
    expect_equal(tabs$dilution$Sample, c('A', 'B'))
    expect_equal(tabs$dilution[['Measured dilutions']], c('2–4 (2)', '2–4 (2)'))
    expect_equal(tabs$dilution[['Compared dilutions']], c('2', '2'))
    # the dilutions as a range with their number, whatever their order and count
    expect_equal(LinearityApp:::dilution_range(c(1000, 10, 100, 50)), '10–1000 (4)')
    expect_equal(LinearityApp:::dilution_range(c(4, NA, 2, 2)), '2–4 (2)')
    expect_equal(LinearityApp:::dilution_range(5), '5')
    expect_equal(tabs$dilution$Accepted, c('✓', '✗ CV'))
    expect_equal(tabs$dilution[['Mean over dilutions']], as.character(signif(unique(d$overall), 3)))
    # one row per sample and dilution: the wells, the two means and the deviation
    expect_equal(names(tabs$dilution_detail), c('Sample', 'DF', 'n', 'Quantified', 'Mean of replicates',
                                                'Mean over dilutions', 'Deviation'))
    expect_equal(nrow(tabs$dilution_detail), 4)
    expect_equal(tabs$dilution_detail[['Mean of replicates']], as.character(signif(d$mean, 3)))
    s <- r$quality$samples
    expect_equal(s$flag[s$sample.name == 'B'], c('Dilution non-linear', 'Dilution non-linear'))
    expect_match(message_text(r$notes), 'Non-linear dilutions in 1', all = FALSE)

    expect_null(dilution_linearity(s[s$sample.name == 'A' & s$dilution == 2, ]))

    # values outside the limits are highlighted in the app, not in the exports
    plain <- quality_tables(r$quality, 'en')$dilution
    expect_false(any(grepl('crit-fail', unlist(plain), fixed = TRUE)))
    marked <- quality_tables(r$quality, 'en', highlight = TRUE)$dilution
    b <- marked$Sample == 'B'
    expect_true(grepl('crit-fail', marked$CV.between[b], fixed = TRUE))
    # sample B fails by its CV; with a strict limit its deviations fail and are highlighted too
    strict_d <- d
    strict_d$pass <- FALSE
    strict <- quality_tables(list(dilution = strict_d, criteria = qc_criteria(dilution_bias = 1)), 'en',
                             highlight = TRUE)
    expect_equal(grepl('crit-fail', strict$dilution_detail$Deviation, fixed = TRUE), abs(d$deviation) > 1)
    expect_true(any(abs(d$deviation) > 1))
    expect_match(strict$dilution$Accepted[2], '✗ CV, deviation', fixed = TRUE)
    expect_true(grepl('crit-fail', marked$Accepted[b], fixed = TRUE))
    expect_false(any(grepl('crit-fail', unlist(marked[!b, ]), fixed = TRUE)))
    # the texts from the data are escaped in the marked table
    odd <- d
    odd$sample.name <- '<b>A</b>'
    expect_equal(quality_tables(list(dilution = odd), 'en', highlight = TRUE)$dilution$Sample[1],
                 '&lt;b&gt;A&lt;/b&gt;')
})

test_that('each sample of the dilution plot has its own colour', {
    samples <- data.frame(name = rep(c('A', 'B', 'C'), each = 2), dilution = rep(c(2, 4), 3),
                          od = c(0.4, 0.2, 0.4, 0.3, 0.3, 0.15))
    r <- calculate(run_data(samples = samples), 'LRM', linear = TRUE)
    p <- plot_dilution_linearity(r$quality$dilution)
    built <- ggplot2::ggplot_build(p)
    colours <- unique(built$data[[3]]$colour)
    expect_length(colours, 3)
    # the non-linear sample is dashed, also in the legend
    expect_equal(sort(unique(as.character(built$data[[3]]$linetype))), c('dashed', 'solid'))
    expect_equal(unname(p$guides$guides$colour$params$override.aes$linetype), c('solid', 'dashed', 'solid'))
    expect_equal(dilution_samples(r$quality$dilution), 3)
    expect_gt(dilution_plot_height(20), dilution_plot_height(2))
    expect_length(unique(dilution_palette(12)), 12)
})

test_that('quality controls follow the 4-6-X rule', {
    qc <- data.frame(id = c('QC-L', 'QC-L', 'QC-H', 'QC-H'), nominal = c(4, 4, 40, 40),
                     od = 0.02 * c(4, 4.6, 40, 41))
    r <- calculate(run_data(qc = qc), 'LRM', linear = TRUE)
    q <- r$quality$qc
    expect_equal(q$levels$id, c('QC-L', 'QC-H'))
    expect_equal(q$levels$n.pass, c(2, 2))     # 4.6 / 4 = +15 %, within the 20 % limit
    expect_true(q$accepted)

    qc$od[1:2] <- 0.02 * c(6, 6)               # both QC-L wells +50 %
    r <- calculate(run_data(qc = qc), 'LRM', linear = TRUE)
    expect_false(r$quality$qc$levels$pass[1])
    expect_false(r$quality$qc$accepted)
    expect_false(r$quality$accepted)
    expect_match(message_text(r$quality$reasons), 'quality controls do not meet', all = FALSE)
})

test_that('the rounding shown cannot change the status of a quality control or a sample', {
    # nominal 10 read at 12.004: +20.04 % fails the limit of 20 %, which 12.0 would pass
    qc <- data.frame(id = 'QC-M', nominal = 10, od = 0.02 * 12.004)
    r <- calculate(run_data(qc = qc), 'LRM', linear = TRUE)
    expect_equal(r$qc$conc, 12.004, tolerance = 1e-9)
    w <- r$quality$qc$wells
    expect_equal(w$bias.limit, 20)
    expect_equal(w$bias, 20.04, tolerance = 1e-6)
    expect_false(w$pass)
    expect_false(r$quality$qc$accepted)
    # only the cells follow the rounding
    expect_equal(round_result(r$qc, signif, 3)$conc, 12)
    expect_equal(round_result(r$qc, signif, 5)$conc, 12.004)
    expect_equal(round_result(r$qc, signif, 3)$recovery, 120)
    expect_equal(round_result(r$qc, round, 1)$recovery, 120)
    expect_null(round_result(NULL))
    # the report shows the OD with four significant digits
    expect_equal(round_result(data.frame(OD = 0.30004, OD.corrected = 4.00004e-5))$OD.corrected, 4e-5)
    expect_equal(round_result(data.frame(OD = 0.30004))$OD, 0.3)

    # duplicates of 9.9996 and 13.294: CV 20.001 % fails the limit of 20 %; shown with four significant
    # digits (10 and 13.29) they would pass
    samples <- data.frame(name = 'A', dilution = 1, od = 0.02 * c(9.9996, 13.294))
    r <- calculate(run_data(samples = samples), 'LRM', linear = TRUE)
    expect_gt(r$quality$samples$cv[1], 20)
    expect_equal(r$quality$samples$flag[1], 'High CV')
    shown <- round_result(r$result, signif, 4)$conc
    expect_equal(shown, c(10, 13.29))
    expect_lt(cv_percent(shown), 20)
})

test_that('a value exactly on an inclusive limit passes whatever its last binary digit', {
    within_limit <- LinearityApp:::within_limit
    exceeds_limit <- LinearityApp:::exceeds_limit
    on_limit <- 100 * (0.84 - 0.70) / 0.70
    expect_gt(on_limit, 20)                 # 20.000000000000004 in floating point
    expect_true(within_limit(on_limit, 20))
    expect_false(exceeds_limit(on_limit, 20))
    expect_true(within_limit(-on_limit, 20))
    # the limit stays strict for any real difference
    expect_equal(within_limit(c(20.0001, 20.04, -20.04, NA), 20), c(FALSE, FALSE, FALSE, FALSE))
    expect_equal(exceeds_limit(c(20.0001, 19.99, NA), 20), c(TRUE, FALSE, FALSE))

    # the calibration OD = C with an inner level of 0.70 read at 0.84 in both replicates: +20 %, CV 0
    lv <- c(0.1, 0.35, 0.7, 1.4, 2.8, 5.6)
    std <- data.frame(conc = rep(lv, each = 2), OD = rep(lv, each = 2))
    std$OD[std$conc == 0.7] <- 0.84
    fit <- fit_curve(std, 'LIN')
    fit$par[c('a', 'b')] <- c(0, 1)
    st <- assess_standards(fit, wells = data.frame(conc = fit$x, OD = fit$y))
    level <- st[st$conc == 0.7, ]
    expect_equal(level$bias.limit, 20)
    expect_gt(level$bias, 20)
    expect_equal(level$calc.cv, 0)
    expect_equal(level$status, 'pass')
    expect_true(level$pass)
    # shown as 20.0 next to its pass, not highlighted, a green diamond
    tab <- quality_tables(list(standards = st), 'en', highlight = TRUE)$standards
    row <- tab[tab$Concentration == '0.7', ]
    expect_equal(row[['Bias, %']], '20.0')
    expect_false(any(grepl('crit-fail', unlist(row), fixed = TRUE)))
    expect_equal(LinearityApp:::pct_limit(on_limit, 20), '20.0')
    r <- list(fit = fit, quality = list(standards = st), standard_data = std, exclusions = NULL)
    b <- ggplot2::ggplot_build(LinearityApp:::plot_bias(r))
    means <- b$data[[5]]
    expect_equal(means$fill[abs(means$x - 0.7) < 1e-9], '#1b5e20')     # LIN: linear concentration axis
    expect_equal(nrow(b$data[[6]]), 0)       # no well circled beyond its limit

    # a QC of 0.70 read at 0.84 passes as well
    qc <- assess_qc(data.frame(nominal = 0.7, conc = 0.84), range(lv))
    expect_true(qc$wells$pass)
    expect_true(qc$accepted)

    # 7 of 10 levels with min_fraction 0.7: 0.7 * 10 is 7.000000000000001, 7 levels are needed, not 8
    levels <- data.frame(conc = 1:10, pass = rep(c(TRUE, FALSE), c(7, 3)), calc.cv = 5)
    acc <- LinearityApp:::calibration_acceptance(levels, qc_criteria(min_fraction = 0.7, min_levels = 1))
    expect_true(acc$accepted)
})

test_that('a value next to its verdict is never shown equal to the limit it is not', {
    limit_digits <- LinearityApp:::limit_digits
    pct_limit <- LinearityApp:::pct_limit
    x <- c(20.04, 19.96, 20, 18.3, -20.04, 20.0011, NA)
    expect_equal(limit_digits(x, 20), c(2L, 2L, 1L, 1L, 2L, 3L, 1L))
    expect_equal(pct_limit(x, 20), c('20.04', '19.96', '20.0', '18.3', '-20.04', '20.001', ''))
    # a recovery is compared with 100 % +- the limit
    expect_equal(limit_digits(c(120.04, 79.96, 110), 20, center = 100), c(2L, 2L, 1L))
    # limits per value
    expect_equal(pct_limit(c(25.03, 25.03), c(25, 20)), c('25.03', '25.0'))

    # the QC read at 12.004 fails by +20.04 %: so in the table of the QC and in the results
    qc <- data.frame(id = 'QC-M', nominal = 10, od = 0.02 * 12.004)
    r <- calculate(run_data(qc = qc), 'LRM', linear = TRUE)
    tab <- quality_tables(r$quality, 'en')$qc
    expect_equal(tab[['Bias, %']], '20.04')
    expect_equal(tab$Accepted, '✗')
    expect_equal(round_result(r$qc, signif, 3, r$quality$qc$wells$bias.limit)$recovery, 120.04)
    expect_equal(round_result(r$qc, signif, 3)$recovery, 120)

    # duplicates with a CV of 20.001 %: High CV, shown as 20.001 in the table of the replicates
    samples <- data.frame(name = 'A', dilution = 1, od = 0.02 * c(9.9996, 13.294))
    r <- calculate(run_data(samples = samples), 'LRM', linear = TRUE)
    s <- r$quality$samples
    tab <- quality_tables(list(samples = s), 'en')$samples
    expect_equal(tab[['CV, %']], '20.001')
    expect_equal(tab$Precision, 'High CV')
    expect_match(quality_tables(list(samples = s), 'en', highlight = TRUE)$samples[['CV, %']], 'crit-fail')
    # away from the limit, one decimal as before
    samples$od <- 0.02 * c(10, 11)
    s <- calculate(run_data(samples = samples), 'LRM', linear = TRUE)$quality$samples
    expect_equal(quality_tables(list(samples = s), 'en')$samples[['CV, %']], sprintf('%.1f', s$cv))
})

test_that('a replicate set without a value gives the range status of its wells', {
    s <- data.frame(sample.name = c('A', 'B', 'C'), dilution = 1, n = 2, n.quantified = c(0, 0, 0),
                    mean = NA_real_, sd = NA_real_, cv = NA_real_, cv.limit = 20, cv.status = 'not_assessable',
                    flag = c('OD <= blank', 'High CV; Dilution non-linear; > ULOQ', NA))
    expect_equal(quality_tables(list(samples = s), 'en')$samples$Precision,
                 c('No result (OD <= blank)', 'No result (Above)', 'No result'))
    expect_equal(quality_tables(list(samples = s), 'en', highlight = TRUE)$samples$Precision[1],
                 'No result (OD &lt;= blank)')
    s$sources <- '2 Subst'
    expect_equal(quality_tables(list(samples = s), 'en')$samples[['Precision']][3], 'No value')
})

test_that('quality tables and summary are translated', {
    qc <- data.frame(id = 'QC-M', nominal = 10, od = 0.2)
    samples <- data.frame(name = c('A', 'A'), dilution = c(1, 2), od = c(0.4, 0.2))
    r <- calculate(run_data(samples = samples, qc = qc), 'LRM', linear = TRUE)
    for (lang in supported_languages()) {
        tabs <- quality_tables(r$quality, lang)
        expect_equal(names(tabs$standards)[1], tr('col.conc', lang))
        expect_equal(nrow(tabs$standards), 7)
        expect_false(is.null(tabs$qc))
        expect_false(is.null(tabs$dilution))
        expect_equal(nrow(tabs$curve), 3)
        s <- LinearityApp:::quality_summary(r, lang)
        expect_equal(s$title, tr('quality.accepted', lang))
    }
})

test_that('example plate passes the quality assessment', {
    r <- calculate(check_assay(read_assay(sample_path('bca_plate.xlsx'))), 'QRM')
    expect_true(r$quality$accepted)
    expect_equal(r$quality$calibration$n_pass, 7)
    expect_equal(nrow(r$quality$samples), 8)
    expect_true(all(r$quality$dilution$pass))
})

test_that('aggregated results include SD and CV', {
    res <- data.frame(sample.name = c('A', 'A', 'B'), conc = c(1, 3, NA))
    out <- aggregate_result(res, 'sample.name')
    expect_equal(out$sd, c(signif(sqrt(2), 3), NA))
    expect_equal(out$cv, c(round(100 * sqrt(2) / 2, 1), NA))
})

test_that('the type of analysis sets the criteria; none gives no criteria', {
    shiny::testServer(LinearityApp:::mod_criteria_server, args = list(lang = 'en'), {
        expect_equal(session$returned$type(), 'none')
        expect_error(session$returned$criteria(), class = 'shiny.silent.error')
        expect_match(output$view_standards$html, 'No type of analysis is chosen', fixed = TRUE)
        # a preset fixes every limit and rule, whatever the inputs of the editor
        session$setInputs(type = 'ich_m10', std_bias = 50, edge_levels = 'fit', singlets = 'reject')
        expect_equal(session$returned$criteria(), qc_criteria())
        session$setInputs(type = 'colorimetric')
        cr <- session$returned$criteria()
        expect_equal(c(cr$std_bias, cr$std_bias_edge, cr$cv, cr$cv_edge, cr$min_fraction, cr$min_levels),
                     c(15, 20, 15, 20, 0.8, 5))
        expect_equal(c(cr$sample_cv, cr$sample_cv_edge, cr$qc_bias, cr$dilution_cv), c(15, 20, 15, 15))
        expect_equal(cr$edge_levels, 'plan')
        expect_match(output$view_standards$html, 'Colorimetric assay', fixed = TRUE)
        expect_false(grepl('<input', output$view_standards$html, fixed = TRUE))
    })
})

test_that('the custom criteria are read from the editor', {
    shiny::testServer(LinearityApp:::mod_criteria_server, args = list(lang = 'en'), {
        session$setInputs(type = 'custom', std_bias = 15, std_bias_edge = 20, cv = 15, cv_edge = 20,
                          min_fraction = 75, min_levels = 6, sample_cv = 10, sample_cv_edge = 12,
                          qc_bias = 15, qc_bias_edge = 20, qc_fraction = 67, qc_level_fraction = 50,
                          dilution_bias = 20, dilution_cv = 20, range = 'all', singlets = 'reject',
                          replicate_loss = 'reject', edge_levels = 'fit', single_replicate = 'withhold')
        cr <- session$returned$criteria()
        expect_equal(cr$std_bias, 15)
        expect_equal(cr$min_fraction, 0.75)
        expect_equal(c(cr$sample_cv, cr$sample_cv_edge), c(10, 12))
        expect_equal(cr$range, 'all')
        expect_false(cr$singlets)
        expect_equal(c(cr$replicate_loss, cr$edge_levels, cr$single_replicate), c('reject', 'fit', 'withhold'))
        # the rules are shown for reference with the samples and the standards
        expect_match(output$view_samples$html, 'Withhold the result', fixed = TRUE)
        expect_match(output$view_standards$html, 'Lowest and highest level in the fit', fixed = TRUE)
        session$setInputs(cv = -5)
        expect_error(session$returned$criteria(), 'Invalid acceptance criteria')
        # the editor is filled with the values of a preset, rules included
        updated <- list()
        local_mocked_bindings(
            updateNumericInput = function(session, inputId, value, ...) updated[[inputId]] <<- value,
            updateRadioButtons = function(session, inputId, selected, ...) updated[[inputId]] <<- selected,
            .package = 'shiny')
        session$setInputs(fill_colorimetric = 1)
        expect_equal(updated$std_bias, 15)
        expect_equal(updated$min_fraction, 80)
        expect_equal(updated$qc_fraction, 66.7)
        expect_equal(c(updated$edge_levels, updated$singlets, updated$single_replicate), c('plan', 'accept', 'report'))
    })
    expect_setequal(unique(LinearityApp:::criteria_fields()$part), c('standards', 'samples'))
})

test_that('the presets of the criteria', {
    presets <- criteria_presets()
    expect_named(presets, c('ich_m10', 'colorimetric'))
    d <- qc_criteria()
    expect_equal(presets$ich_m10, d[names(presets$ich_m10)])
    expect_equal(unlist(presets$colorimetric), c(std_bias = 15, std_bias_edge = 20, cv = 15, cv_edge = 20,
                                                 min_fraction = 0.8, min_levels = 5))
    expect_equal(LinearityApp:::preset_criteria('ich_m10'), d)
    editor <- as.character(LinearityApp:::mod_criteria_edit_ui('criteria', 'en'))
    expect_match(editor, 'Bias at boundary calibrators', fixed = TRUE)
    expect_match(editor, 'Lowest and highest level in the fit', fixed = TRUE)
    expect_match(editor, 'id="criteria-single_replicate"', fixed = TRUE)
    expect_false(grepl('LLOQ', editor, fixed = TRUE))
    types <- as.character(LinearityApp:::mod_criteria_type_ui('criteria', 'en'))
    expect_match(types, 'LBA (ICH M10)', fixed = TRUE)
    expect_match(types, 'value="none" checked', fixed = TRUE)
})

test_that('the boundary calibrators of the fit are a choice of the custom criteria only', {
    expect_equal(qc_criteria()$edge_levels, 'plan')
    expect_error(qc_criteria(edge_levels = 'range'), 'edge_levels')
    shiny::testServer(LinearityApp:::mod_criteria_server, args = list(lang = 'en'), {
        session$setInputs(type = 'ich_m10', edge_levels = 'fit')
        expect_equal(session$returned$criteria()$edge_levels, 'plan')
        session$setInputs(type = 'colorimetric')
        expect_equal(session$returned$criteria()$edge_levels, 'plan')
        session$setInputs(type = 'custom')
        expect_equal(session$returned$criteria()$edge_levels, 'fit')
        session$setInputs(edge_levels = 'plan')
        expect_equal(session$returned$criteria()$edge_levels, 'plan')
    })
})

test_that('a boundary calibrator of the plate plan keeps its limits when the fit gets narrower', {
    # Levels 1-64; both wells of 1 are excluded; level 2 reads about 23 % high
    f <- function(x) 0.01 * x
    conc <- c(1, 2, 4, 8, 16, 32, 64)
    data <- synthetic_data(f, conc = conc)
    two <- which(data$type == 'standard' & data$conc == 2)
    data$OD[two] <- f(2 * 1.325) + 0.05
    keys <- well_keys(data)
    exclude <- data.frame(key = keys[data$type == 'standard' & data$conc == 1], reason = 'bubble')
    level <- function(st, lv) st[st$conc == lv, ]

    r <- calculate(data, 'LIN', exclude = exclude)
    st <- r$quality$standards
    expect_gt(level(st, 2)$bias, 20)
    expect_lt(level(st, 2)$bias, 25)
    # the role in the plan and the position in the fit are kept apart
    expect_equal(unlist(level(st, 1)[c('role', 'position')], use.names = FALSE), c('lowest', 'none'))
    expect_equal(unlist(level(st, 2)[c('role', 'position')], use.names = FALSE), c('inner', 'lowest'))
    expect_equal(unlist(level(st, 64)[c('role', 'position')], use.names = FALSE), c('highest', 'highest'))
    # level 2 keeps the limits of an inner calibrator, level 1 those of the boundary
    expect_equal(c(level(st, 2)$bias.limit, level(st, 2)$cv.limit), c(20, 20))
    expect_equal(level(st, 1)$bias.limit, 25)
    expect_equal(level(st, 2)$status, 'fail')
    expect_match(message_text(r$notes),
                 'The fit begins at 2: .* keeps the limits of an inner calibrator of the plan \\(bias ±20 %, CV 20 %\\)',
                 all = FALSE)

    # the same limit in the table, the plot, the individual points and the effect of the exclusions
    tab <- quality_tables(r$quality, 'en')$standards
    expect_equal(tab[['Limit, ±%']][tab$Concentration == '2'], '20')
    expect_equal(tab$Accepted[tab$Concentration == '2'], '✗ bias')
    p <- LinearityApp:::plot_bias(r)
    limits <- p$layers[[2]]$data
    expect_equal(limits$upper[limits$conc == 2], 20)
    pts <- LinearityApp:::standard_points_table(r, 'en', highlight = TRUE)
    expect_true(all(grepl('crit-fail', pts[['Bias, %']][pts$Nominal == '2'], fixed = TRUE)))
    e <- r$exclusion_effect
    bc <- e$back_calc
    limit <- ifelse(bc$conc %in% c(1, 64), 25, 20)
    within <- function(err, used) sum(abs(err[used]) <= limit[used])
    s <- e$summary
    expect_equal(s$refitted[s$statistic == 'n_wells_within'], within(bc$error.refitted, !bc$excluded))
    expect_equal(s$original[s$statistic == 'n_wells_within'], within(bc$error.original, rep(TRUE, nrow(bc))))
    expect_false(any(abs(bc$error.refitted[bc$conc == 2]) <= 20))

    # the rule of the fit, when the method states it: level 2 is a boundary calibrator of the fit
    loose <- calculate(data, 'LIN', exclude = exclude, criteria = qc_criteria(edge_levels = 'fit'))
    st <- loose$quality$standards
    expect_equal(unlist(level(st, 2)[c('role', 'position')], use.names = FALSE), c('inner', 'lowest'))
    expect_equal(level(st, 2)$bias.limit, 25)
    expect_equal(level(st, 2)$status, 'pass')
    expect_match(message_text(loose$notes), 'judged as a boundary calibrator \\(bias ±25 %, CV 25 %\\)', all = FALSE)
    expect_true(any(grepl('пограничный',
                          message_text(loose$notes, 'ru'), fixed = TRUE)))

    # without exclusions the plan and the fit agree: no note
    plain <- calculate(data, 'LIN')
    expect_false(any(grepl('The fit begins at', message_text(plain$notes), fixed = TRUE)))
    st <- plain$quality$standards
    expect_equal(st$role, st$position)
})

test_that('the criteria of the samples are shown for reference', {
    presets <- criteria_presets('samples')
    d <- qc_criteria()
    expect_equal(presets$ich_m10, d[names(presets$ich_m10)])
    expect_setequal(names(presets$ich_m10),
                    LinearityApp:::criteria_fields()$name[LinearityApp:::criteria_fields()$part == 'samples'])
    expect_equal(unlist(presets$colorimetric[c('sample_cv', 'qc_bias', 'dilution_bias', 'dilution_cv')]),
                 c(sample_cv = 15, qc_bias = 15, dilution_bias = 15, dilution_cv = 15))
    view <- function(lang) {
        as.character(LinearityApp:::criteria_view(LinearityApp:::preset_criteria('colorimetric'), 'colorimetric',
                                                  'samples', lang))
    }
    ui <- view('en')
    expect_match(ui, 'Colorimetric assay', fixed = TRUE)
    expect_match(ui, 'CV near boundary calibrators', fixed = TRUE)
    expect_match(ui, '66.7', fixed = TRUE)                     # fractions shown rounded
    expect_match(ui, 'Report the value', fixed = TRUE)
    expect_false(grepl('LLOQ|ULOQ', ui))
    expect_false(grepl('LLOQ|ULOQ|НПКО|ВПКО', view('ru')))
})

test_that('the verdict of the calibration is shown with the model parameters', {
    r <- calculate(run_data(bias = c('3' = 1.5, '5' = 0.6)), 'LRM')
    html <- as.character(LinearityApp:::verdict_ui(r, 'ru'))
    expect_match(html, 'Калибровка отклонена', fixed = TRUE)
    expect_match(html, 'alert-danger', fixed = TRUE)
    ok <- calculate(run_data(), 'LRM')
    html <- as.character(LinearityApp:::verdict_ui(ok, 'en', unit = '\u00b5M'))
    expect_match(html, 'Calibration accepted \u00b7 7 of 7 levels passed', fixed = TRUE)
    expect_match(html, 'Accepted calibration range: 1\u201364 \u00b5M.', fixed = TRUE)
    expect_match(as.character(LinearityApp:::verdict_ui(ok, 'en')), 'range: 1\u201364.</p>', fixed = TRUE)
    # no level needs attention
    expect_false(grepl('<details', html, fixed = TRUE))

    # a level not accepted inside an accepted range: the criterion with its value and limit, and the wells of the fit
    gap <- calculate(run_data(bias = c('4' = 1.4)), 'LRM')
    expect_true(gap$quality$calibration$accepted)
    html <- as.character(LinearityApp:::verdict_ui(gap, 'en'))
    expect_match(html, 'Calibration accepted \u00b7 6 of 7 levels passed', fixed = TRUE)
    expect_match(html, 'S4 (8) failed accuracy. Mean bias of the back-calculated concentrations was +', fixed = TRUE)
    expect_match(html, '(limit \u00b120%). Both wells, row 5 and row 12, were included in the fit.</summary>',
                 fixed = TRUE)
    # the line opens on the wells of the level
    expect_match(html, '<td>row 12</td>', fixed = TRUE)

    # failing quality controls reject the run, not the calibration
    qc <- calculate(run_data(qc = data.frame(id = 'QC-M', nominal = 10, od = 0.9)), 'LRM')
    expect_false(qc$quality$accepted)
    expect_match(as.character(LinearityApp:::verdict_ui(qc, 'en')), 'Calibration accepted', fixed = TRUE)
})

test_that('the bias of the back-calculated standards is plotted along the concentration', {
    r <- calculate(run_data(bias = c('4' = 1.4)), 'LRM')
    p <- LinearityApp:::plot_bias(r, xtitle = 'x', lang = 'en')
    expect_s3_class(p, 'ggplot')
    b <- ggplot2::ggplot_build(p)
    # wells, limits and level means
    bc <- back_calculate(r$fit)
    expect_equal(nrow(p$data), sum(!is.na(bc$calc)))
    expect_equal(p$data$bias, (bc$recovery - 100)[!is.na(bc$calc)])
    means <- b$data[[5]]
    expect_equal(nrow(means), sum(!is.na(r$quality$standards$bias)))
    # the level of 8 is not accepted: a red diamond
    expect_true('#c62828' %in% means$fill)
    # the limits applied: wider at the ends
    upper <- b$data[[2]]$y
    expect_equal(max(upper), 25)
    expect_equal(min(upper), 20)
    expect_equal(p$labels$y, 'Bias, %')
    expect_equal(LinearityApp:::plot_bias(r, lang = 'ru')$labels$y, 'Смещение, %')
})

test_that('the equation of the model is written in the reports', {
    eq <- function(model) {
        LinearityApp:::model_equation_text(list(model = model, log_scale = LinearityApp:::model_log_scale(model)))
    }
    expect_equal(eq('LRM'), 'log₁₀(OD) = a + b · log₁₀(C)')
    expect_equal(eq('QRM'), 'log₁₀(OD) = a + b · log₁₀(C) + c · [log₁₀(C)]²')
    expect_equal(eq('LIN'), 'OD = a + b · C')
    expect_equal(eq('QUAD'), 'OD = a + b · C + c · C²')
    expect_equal(eq('4PL'), 'OD = d + (a − d) / (1 + (C / c)ᵇ)')
    expect_equal(eq('5PL'), 'OD = d + (a − d) / [1 + (C / c)ᵇ]ᵍ')
    r <- calculate(run_data(), 'LRM')
    for (type in c('short', 'detailed')) {
        blocks <- LinearityApp:::report_blocks(type, date = '2026-11-21', title = 't', method = 'm',
                                               equation = LinearityApp:::model_equation_text(r$fit),
                                               diagnostics = LinearityApp:::report_run_diagnostics(r),
                                               model_table = get_coef_ci(r$fit), result_table = r$result)
        expect_equal(report_values(blocks)[[tr('report.equation', 'en')]], 'log₁₀(OD) = a + b · log₁₀(C)')
        # the last parameter, right before the coefficients
        i <- which(vapply(blocks, function(x) {
            identical(x$type, 'params') && tr('report.equation', 'en') %in% vapply(x$items, `[[`, '', 'label')
        }, logical(1)))
        expect_length(i, 1)
        expect_equal(blocks[[i]]$items[[length(blocks[[i]]$items)]]$label, tr('report.equation', 'en'))
        expect_equal(blocks[[i + 1]]$type, 'table')
        expect_equal(blocks[[i + 1]]$align, 'center')
    }
})

test_that('a rejected calibration has no range, and its concentrations are not reportable', {
    # Griess without background subtraction: only 3.12 and 50 of seven levels are accepted
    r <- calculate(load_sample('griess'), 'LRM', subtract_background = FALSE)
    cal <- r$quality$calibration
    expect_false(cal$accepted)
    expect_equal(c(cal$lloq, cal$uloq), c(3.125, 50))
    html <- as.character(LinearityApp:::verdict_ui(r, 'en', unit = 'nM'))
    expect_match(html, 'Calibration rejected · 2 of 7 levels passed (6 required)', fixed = TRUE)
    expect_false(grepl('Accepted calibration range', html, fixed = TRUE))
    expect_match(html, '<p>Acceptance requires at least 6 of the 7 levels to pass. Levels not accepted:</p>',
                 fixed = TRUE)
    # one line for each level not accepted, from the highest, with the criterion failed
    levels <- regmatches(html, gregexpr('<summary>S[0-9]', html))[[1]]
    expect_equal(sub('<summary>', '', levels), c('S1', 'S3', 'S4', 'S5', 'S7'))
    expect_match(html, 'S1 (100) failed accuracy. Mean bias of the back-calculated concentrations was +46.3%',
                 fixed = TRUE)
    expect_match(html, '+46.3% (limit ±25%).', fixed = TRUE)
    # where a rejected calibration has no range, the levels say nothing about it
    expect_false(grepl('range ends|range starts|included in the fit', html))
    expect_match(html, '<p>Calibration range: not established</p>', fixed = TRUE)
    expect_match(html, '<p>Range applied to the samples: 3.12–50 nM (not reportable)</p>', fixed = TRUE)
    ru <- as.character(LinearityApp:::verdict_ui(r, 'ru'))
    expect_match(ru, 'Диапазон калибровки: не установлен', fixed = TRUE)

    # the concentrations are kept for inspection, with a note instead of a narrowed range
    notes <- message_text(r$notes)
    expect_false(any(grepl('quantification range is limited', notes, fixed = TRUE)))
    expect_match(notes, 'shown for inspection only (column C.est) and are not reportable (range applied to the samples: 3.12–50)',
                 fixed = TRUE, all = FALSE)
    expect_true(all(is.na(r$result$conc)))
    expect_true(any(!is.na(r$result$conc.est)))
    expect_true(all(r$result$flag[!is.na(r$result$conc.est)] == FLAGS$no_range))
    expect_false(any(r$result$included))
    expect_true(all(r$quality$samples$n.quantified == 0))
    expect_true(all(is.na(r$quality$samples$mean)))
    # the report says the same
    s <- LinearityApp:::quality_summary(r, 'en')
    expect_equal(s$range, 'Quantification range: not established (range applied to the samples: 3.12 – 50, not reportable)')
    expect_false(any(grepl('standard levels meet the criteria', s$reasons, fixed = TRUE)))

    # an accepted calibration keeps its range and the note of a narrowed range
    ok <- calculate(load_sample('griess'), 'LRM')
    expect_false(any(grepl('not reportable', message_text(ok$notes), fixed = TRUE)))
    expect_match(LinearityApp:::quality_summary(ok, 'en')$range, '^Quantification range \\(lowest')
})

test_that('a planned singlet is told apart from a replicate left alone', {
    data <- run_data()
    # level 16 is planned as a single well
    data <- data[-which(data$type == 'standard' & data$conc == 16)[1], ]
    std <- calculate(data, 'LIN')$standard_data
    # one of the two wells of level 8 is excluded by the user
    exclude <- data.frame(key = std$.key[std$conc == 8][1], reason = 'bubble')
    r <- calculate(data, 'LIN', exclude = exclude)
    st <- r$quality$standards
    expect_equal(st$status[st$conc == 16], 'pass_singlet')
    expect_equal(st$status[st$conc == 8], 'pass_no_cv')
    expect_equal(c(st$n.planned[st$conc == 8], st$n.measured[st$conc == 8], st$n[st$conc == 8]), c(2, 2, 1))
    expect_true(all(st$pass))
    expect_equal(r$quality$calibration$n_no_cv, 2)

    tab <- quality_tables(r$quality, 'en')$standards
    row <- function(conc) tab[tab$Concentration == conc, ]
    expect_equal(row('16')[['CV of back-calculated, %']], '\u2014')
    expect_equal(row('8')[['CV of back-calculated, %']], 'CV unavailable')
    expect_equal(row('16')$Accepted, '\u2713 singlet')
    expect_equal(row('8')$Accepted, '\u2713 single result')
    expect_equal(names(tab), c('Concentration', 'Mean OD', 'Back-calculated', 'CV of back-calculated, %', 'Bias, %',
                               'Limit, \u00b1%', 'Accepted'))
    # the wells against the plan: all levels in the app and the detailed report, the deviating ones in the short report
    tabs <- quality_tables(r$quality, 'en')
    expect_equal(names(tabs$wells), c('Concentration', 'Planned', 'Fitted', 'Back-calculated', 'Lost wells'))
    expect_equal(nrow(tabs$wells), nrow(tab))
    w <- function(conc) tabs$wells[tabs$wells$Concentration == conc, ]
    expect_equal(unlist(w('16')[2:4], use.names = FALSE), c(1, 1, 1))
    expect_equal(unlist(w('8')[2:4], use.names = FALSE), c(2, 1, 1))
    expect_equal(w('8')[['Lost wells']], paste0(exclude$key, ': excluded \u2014 bubble'))
    expect_equal(w('16')[['Lost wells']], '')
    expect_equal(tabs$wells_deviating$Concentration, '8')
    # no deviation from the plan: no table
    plain <- quality_tables(calculate(run_data(), 'LIN')$quality, 'en')
    expect_null(plain$wells)
    expect_null(plain$wells_deviating)

    # the reports: the deviating levels in the short one, all levels in the detailed one
    blocks <- function(type) {
        LinearityApp:::report_blocks(type, date = '2026-11-21', title = 't', method = 'm',
                                     model_table = get_coef_ci(r$fit), result_table = r$result,
                                     diagnostics = LinearityApp:::report_run_diagnostics(r),
                                     quality = list(summary = LinearityApp:::quality_summary(r, 'en'), tables = tabs))
    }
    wells_table <- function(b) {
        i <- which(vapply(b, function(x) identical(x$text, 'Wells deviating from the plan'), logical(1)))
        if (length(i) == 0) NULL else b[[i + 1]]$data
    }
    expect_equal(nrow(wells_table(blocks('short'))), 1)
    expect_equal(nrow(wells_table(blocks('detailed'))), nrow(tab))
    none <- LinearityApp:::report_blocks('detailed', date = '2026-11-21', title = 't', method = 'm',
                                         model_table = get_coef_ci(r$fit), result_table = r$result,
                                         diagnostics = LinearityApp:::report_run_diagnostics(r),
                                         quality = list(summary = LinearityApp:::quality_summary(r, 'en'),
                                                        tables = plain))
    expect_null(wells_table(none))

    # singlets concern the plan only; the replicate left alone follows its own rule
    strict <- calculate(data, 'LIN', exclude = exclude, criteria = qc_criteria(singlets = FALSE))
    st <- strict$quality$standards
    expect_equal(st$status[st$conc == 16], 'singlet')
    expect_false(st$pass[st$conc == 16])
    expect_equal(st$status[st$conc == 8], 'pass_no_cv')
    expect_error(qc_criteria(singlets = NA), 'singlets')
    expect_error(qc_criteria(replicate_loss = 'allow'), 'replicate_loss')
})

test_that('a standard level that lost a replicate follows an explicit rule', {
    data <- run_data()
    keys <- well_keys(data)
    eight <- keys[data$type == 'standard' & data$conc == 8]
    status <- function(r) r$quality$standards$status[r$quality$standards$conc == 8]
    reject <- qc_criteria(replicate_loss = 'reject')
    # excluded by the user with a reason: accepted by default, not with the strict rule
    excl <- data.frame(key = eight[1], reason = 'Outlier')
    expect_equal(status(calculate(data, 'LIN', exclude = excl)), 'pass_no_cv')
    strict <- calculate(data, 'LIN', exclude = excl, criteria = reject)
    expect_equal(status(strict), 'replicate_lost')
    expect_false(strict$quality$standards$pass[strict$quality$standards$conc == 8])
    tab <- quality_tables(strict$quality, 'en')$standards
    expect_equal(tab$Accepted[tab$Concentration == '8'], '\u2717 replicate lost')
    wells <- quality_tables(strict$quality, 'en')$wells
    expect_equal(unlist(wells[wells$Concentration == '8', 2:4], use.names = FALSE), c(2, 1, 1))
    # no OD: not a documented loss, whatever the rule
    missing <- data
    missing$OD[keys == eight[1]] <- NA
    r <- calculate(missing, 'LIN')
    expect_equal(status(r), 'replicate_lost')
    tab <- quality_tables(r$quality, 'en')$wells
    expect_equal(tab[['Lost wells']][tab$Concentration == '8'], paste0(eight[1], ': no OD'))
    expect_equal(status(calculate(missing, 'LIN', criteria = reject)), 'replicate_lost')
    # OD <= blank left out automatically (log-log): not a documented loss either
    low <- data
    low$OD[keys == eight[1]] <- 0.01
    r <- calculate(low, 'LRM')
    expect_equal(status(r), 'replicate_lost')
    tab <- quality_tables(r$quality, 'ru')$wells
    expect_match(tab[[tr('col.lost', 'ru')]][tab[[1]] == '8'], 'OD \u2264 \u0431\u043b\u0430\u043d\u043a\u0430, \u0438\u0441\u043a\u043b\u044e\u0447\u0435\u043d\u0430 \u0438\u0437 \u043f\u043e\u0434\u0433\u043e\u043d\u043a\u0438', fixed = TRUE)
    # both replicates kept: the rule does not apply
    expect_equal(status(calculate(data, 'LIN', criteria = reject)), 'pass')
    # with the same data a planned singlet and a replicate left alone are told apart by the rules, not silently
    single <- data[-which(keys == eight[1]), ]
    expect_equal(status(calculate(single, 'LIN', criteria = qc_criteria(singlets = FALSE))), 'singlet')
    expect_equal(status(calculate(missing, 'LIN', criteria = qc_criteria(singlets = FALSE))), 'replicate_lost')
})

test_that('the CV criterion of the standards uses back-calculated concentrations', {
    fit <- calculate(run_data(), 'LRM')$fit
    st <- assess_standards(fit)
    bc <- back_calculate(fit)
    expect_equal(st$calc.cv[1], LinearityApp:::cv_percent(bc$calc[bc$conc == st$conc[1]]))
    strict <- assess_standards(fit, qc_criteria(cv = 0.001, cv_edge = 0.001))
    expect_equal(strict$pass, is.na(st$calc.cv) | st$calc.cv <= 0.001)
    tab <- quality_tables(list(standards = st), 'en')$standards
    expect_true('CV of back-calculated, %' %in% names(tab))
    expect_false(any(grepl('OD, %', names(tab), fixed = TRUE)))
    # a level failing by its CV alone says so (the replicates of the Griess standards differ)
    strict <- assess_standards(calculate(load_sample('griess'), 'LRM')$fit, qc_criteria(cv = 5, cv_edge = 5))
    by_cv <- strict$status == 'fail' & abs(strict$bias) <= strict$bias.limit
    expect_true(any(by_cv))
    tab <- quality_tables(list(standards = strict), 'en')$standards
    # the table runs from the highest concentration
    expect_equal(tab$Accepted[rev(by_cv)], rep('✗ CV', sum(by_cv)))
    ru <- quality_tables(list(standards = strict), 'ru')$standards
    expect_equal(ru[[tr('col.pass', 'ru')]][rev(by_cv)], rep('✗ CV', sum(by_cv)))
})

test_that('a failed level is marked with the criterion it fails', {
    status <- LinearityApp:::standard_status
    s <- c('fail', 'fail', 'fail', 'pass', 'replicate_lost')
    b <- c(TRUE, FALSE, TRUE, FALSE, FALSE)
    cv <- c(FALSE, TRUE, TRUE, FALSE, TRUE)
    expect_equal(status(s, 'en', b, cv), c('✗ bias', '✗ CV', '✗ bias, CV', '✓',
                                           '✗ replicate lost'))
    expect_equal(status(s, 'ru', b, cv)[c(1, 3)], c('✗ смещение', '✗ смещение, CV'))
    # without the criteria, the mark alone
    expect_equal(status('fail', 'en'), '✗')
    # a level reading 40 % high fails by its bias
    r <- calculate(run_data(bias = c('4' = 1.4)), 'LRM')
    tab <- quality_tables(r$quality, 'en')$standards
    expect_equal(tab$Accepted[tab$Concentration == '8'], '✗ bias')
})

test_that('the bias plot tells a level failing by its CV from one failing by its bias', {
    fit_r <- calculate(run_data(bias = c('4' = 1.4)), 'LRM')
    b <- ggplot2::ggplot_build(LinearityApp:::plot_bias(fit_r))
    means <- b$data[[5]]
    # the level of 8 fails by its bias: a red diamond; both of its wells are circled
    expect_equal(sum(means$fill == '#c62828'), 1)
    expect_false('white' %in% means$fill)
    st <- fit_r$quality$standards
    beyond <- b$data[[6]]
    expect_equal(nrow(beyond), 2)
    expect_equal(nrow(b$data[[7]]), 0)

    # a strict CV on the Griess standards: levels fail by their CV alone, as white diamonds marked CV
    r <- calculate(load_sample('griess'), 'LRM', criteria = qc_criteria(cv = 5, cv_edge = 5))
    st <- r$quality$standards
    by_cv <- st$status == 'fail' & abs(st$bias) <= st$bias.limit
    expect_true(any(by_cv))
    b <- ggplot2::ggplot_build(LinearityApp:::plot_bias(r))
    means <- b$data[[5]]
    expect_equal(sum(means$fill == 'white'), sum(by_cv))
    expect_true(all(means$colour[means$fill == 'white'] == '#c62828'))
    expect_equal(nrow(b$data[[7]]), sum(st$status == 'fail' & st$calc.cv > st$cv.limit, na.rm = TRUE))
    expect_true(all(b$data[[7]]$label == 'CV'))
})

test_that('the bias plot keeps a level without back-calculated wells and says it is unavailable without any', {
    truth <- function(x) 0.05 + 2 / (1 + (1 / x)^3)
    data <- synthetic_data(truth, conc = c(0.25, 0.5, 1, 2, 4, 8, 16, 32), sample_od = 0.5)
    # both wells of the top level read above the plateau of the curve
    data$OD[data$type == 'standard' & data$conc == 32] <- c(2.3, 2.35)
    r <- calculate(data, '4PL')
    st <- r$quality$standards
    expect_equal(st$n.calc[st$conc == 32], 0)
    p <- LinearityApp:::plot_bias(r)
    b <- ggplot2::ggplot_build(p)
    # no well and no mean at the level, which is labelled at the bottom of the panel, not placed at zero
    expect_false(32 %in% p$data$conc)
    expect_false(any(abs(b$data[[5]]$x - log10(32)) < 1e-9))
    label <- b$data[[8]]
    expect_equal(nrow(label), 1)
    expect_equal(label$x, log10(32))
    expect_equal(label$y, -Inf)
    expect_equal(label$label, '0/2 calculated')
    # as large as the axis labels (12 pt), not hidden at the bottom
    expect_equal(label$size, 4)
    expect_equal(LinearityApp:::plot_bias(r, lang = 'ru')$layers[[8]]$data$label, '0/2 рассчитано')
    # the level stays inside the concentration axis
    expect_true(log10(32) <= b$layout$panel_params[[1]]$x.range[2])

    # no level back-calculated: a panel that says so instead of no plot
    f <- function(x) 1 + (x - 3)^2
    q <- calculate(synthetic_data(f, conc = c(1, 2, 3, 4, 5), sample_od = c(2, 10)), 'QUAD')
    p <- LinearityApp:::plot_bias(q)
    expect_s3_class(p, 'ggplot')
    expect_equal(p$layers[[1]]$aes_params$label,
                 'Bias unavailable: no calibrator wells could be back-calculated')
    expect_match(LinearityApp:::plot_bias(q, lang = 'ru')$layers[[1]]$aes_params$label, '^Смещение недоступно')
})

test_that('standards are sorted by decreasing concentration and failures are highlighted', {
    r <- calculate(run_data(bias = c('4' = 1.4)), 'LRM')
    plain <- quality_tables(r$quality, 'en')$standards
    expect_equal(plain[[1]], as.character(rev(linear_7)))
    expect_false(any(grepl('crit-fail', unlist(plain), fixed = TRUE)))
    marked <- quality_tables(r$quality, 'en', highlight = TRUE)$standards
    failed <- grepl('crit-fail', marked[['Bias, %']], fixed = TRUE)
    expect_equal(marked[[1]][failed], '8')
    expect_match(marked[['Accepted']][failed], '<span class="crit-fail">', fixed = TRUE)
    expect_false(any(grepl('crit-fail', marked[['CV of back-calculated, %']], fixed = TRUE)))
})

test_that('individual standard points are listed from the highest concentration', {
    r <- calculate(run_data(), 'LRM')
    for (lang in supported_languages()) {
        tab <- LinearityApp:::standard_points_table(r, lang)
        expect_equal(nrow(tab), 14)
        expect_equal(names(tab)[c(3, 4, 5, 8)], c(tr('col.nominal', lang), tr('col.od_raw', lang),
                                                  tr('col.od_corrected', lang), tr('col.error', lang)))
    }
    tab <- LinearityApp:::standard_points_table(r, 'en')
    expect_equal(tab$Standard[1:2], c('S1', 'S1'))
    expect_equal(tab$Nominal[1], '64')
    bc <- back_calculate(r$fit)
    top <- bc[bc$conc == 64, ][1, ]
    expect_equal(tab[['Bias, %']][1], sprintf('%.1f', 100 * (top$calc - 64) / 64))
    expect_false(any(grepl('e-', tab[['Abs. error']], fixed = TRUE)))
    expect_false(any(grepl('crit-fail', unlist(tab), fixed = TRUE)))

    # level 4 (conc 8) reads 40 % high: both of its points deviate, the others do not
    r <- calculate(run_data(bias = c('4' = 1.4)), 'LRM')
    marked <- LinearityApp:::standard_points_table(r, 'en', highlight = TRUE)
    failed <- grepl('crit-fail', marked[['Bias, %']], fixed = TRUE)
    expect_equal(marked$Nominal[failed], c('8', '8'))
})

test_that('the equation of each model uses the names of its coefficients', {
    # Standards that reach the plateau: the logistic fits converge on every platform
    conc <- c(1, 2, 4, 8, 16, 32, 64)
    d <- synthetic_data(function(x) 2.5 + (0.05 - 2.5) / (1 + (x / 9)^1.6)^0.8, conc = conc)
    eq <- function(model, linear = FALSE) {
        as.character(LinearityApp:::model_equation_ui(calculate(d, model, linear = linear)$fit))
    }
    expect_match(eq('LRM'), 'log<sub>10</sub>(<i>OD</i>) = <i>a</i> + <i>b</i>', fixed = TRUE)
    expect_false(grepl('<i>c</i>', eq('LRM'), fixed = TRUE))
    expect_match(eq('QRM'), '<i>c</i> \u00b7 [log<sub>10</sub>(<i>C</i>)]<sup>2</sup>', fixed = TRUE)
    expect_match(eq('LRM', linear = TRUE), '<i>OD</i> = <i>a</i>', fixed = TRUE)
    expect_match(eq('LIN'), '^<div[^>]*><i>OD</i> = <i>a</i> \\+ <i>b</i> \u00b7 <i>C</i></div>$')
    expect_match(eq('QUAD'), '<i>OD</i> = <i>a</i> + <i>b</i> \u00b7 <i>C</i> + <i>c</i> \u00b7 <i>C</i><sup>2</sup>',
                 fixed = TRUE)
    expect_match(eq('4PL'), 'eq-frac', fixed = TRUE)
    expect_match(eq('5PL'), ']<sup><i>g</i></sup>', fixed = TRUE)
    for (m in calibration_models()) {
        # the parameters of the model; C50 of the 5PL is derived from them, not in the equation
        coefs <- setdiff(get_coef_ci(calculate(d, m)$fit)$coef, 'C50')
        html <- eq(m)
        for (k in coefs) expect_match(html, paste0('<i>', k, '</i>'), fixed = TRUE)
    }
})

test_that('the report contains the quality section', {
    r <- calculate(check_assay(read_assay(sample_path('bca_plate.xlsx'))), 'QRM')
    path <- tempfile(fileext = '.docx')
    save_report(path, date = '2026-11-14', title = 'Q', plot = get_plots(r), method = 'QRM',
                model_table = get_coef_ci(r$fit), result_table = r$result,
                diagnostics = LinearityApp:::report_run_diagnostics(r),
                quality = list(summary = LinearityApp:::quality_summary(r, 'en'),
                               tables = quality_tables(r$quality, 'en')))
    text <- officer::docx_summary(officer::read_docx(path))$text
    expect_true('Quality of the run' %in% text)
    expect_true('Run accepted' %in% text)
    expect_true('Dilution linearity' %in% text)
})

test_that('the steps show the criteria applied, without inputs', {
    summary <- as.character(LinearityApp:::mod_summary_ui('summary', 'en'))
    curve <- as.character(LinearityApp:::mod_curve_ui('curve', 'en'))
    expect_match(summary, 'id="criteria-view_samples"', fixed = TRUE)
    expect_match(curve, 'id="criteria-view_standards"', fixed = TRUE)
    for (ui in c(summary, curve)) {
        expect_false(grepl('id="criteria-(type|std_bias|sample_cv|single_replicate|singlets|range)"', ui))
    }
    expect_match(curve, 'id="curve-standards"', fixed = TRUE)
    expect_match(curve, 'id="curve-verdict"', fixed = TRUE)
    for (key in c('summary.tab_final', 'summary.tab_estimates', 'summary.tab_infographics')) {
        expect_match(summary, tr(key, 'en'), fixed = TRUE, info = key)
    }
})

test_that('the excluded wells are placed on the residuals and the bias of the back-calculated standards', {
    data <- run_data()
    keys <- calculate(data, 'LRM')$standard_data$.key
    r <- calculate(data, 'LRM', exclude = data.frame(key = keys[c(3, 4)], reason = 'test'))
    fit <- r$fit
    res <- LinearityApp:::resid_points(r)
    expect_equal(sum(!res$excluded), length(fit$x))
    expect_setequal(res$key[res$excluded], keys[c(3, 4)])
    ex <- r$exclusions[match(res$key[res$excluded], r$exclusions$key), ]
    expect_equal(res$y[res$excluded],
                 LinearityApp:::fit_scale(fit, ex$OD) - LinearityApp:::fit_scale(fit, LinearityApp:::curve_fun(fit, ex$conc)))
    bias <- LinearityApp:::bias_points(r)
    expect_setequal(bias$key[bias$excluded], keys[c(3, 4)])
    ex <- r$exclusions[match(bias$key[bias$excluded], r$exclusions$key), ]
    expect_equal(bias$bias[bias$excluded], 100 * LinearityApp:::inverse_fun(fit, ex$OD) / ex$conc - 100)
    # red crosses after the other layers; the wells of the fit and the means are unchanged
    crosses <- function(p) {
        last <- p$layers[[length(p$layers)]]
        c(shape = last$aes_params$shape, colour = last$aes_params$colour, n = nrow(last$data))
    }
    expect_equal(crosses(LinearityApp:::plot_fitted_resid(r)), c(shape = '4', colour = 'red', n = '2'))
    expect_equal(crosses(LinearityApp:::plot_standard_curve(r)), c(shape = '4', colour = 'red', n = '2'))
    p <- LinearityApp:::plot_bias(r)
    expect_equal(crosses(p), c(shape = '4', colour = 'red', n = '2'))
    expect_equal(nrow(p$data), sum(!bias$excluded))
    expect_length(LinearityApp:::plot_bias(calculate(data, 'LRM'))$layers, 8)

    # a weighted fit: the weight of an excluded well comes from its own signal
    w <- calculate(data, 'LRM', weights = '1/y', exclude = data.frame(key = keys[3], reason = 'test'))
    res <- LinearityApp:::resid_points(w)
    ex <- w$exclusions
    raw <- LinearityApp:::fit_scale(w$fit, ex$OD) - LinearityApp:::fit_scale(w$fit, LinearityApp:::curve_fun(w$fit, ex$conc))
    expect_equal(res$y[res$excluded], sqrt(w$fit$weight_fun(ex$conc, ex$OD) / w$fit$w_scale) * raw)
})

test_that('the grouping chosen by the user arranges the rows of the summary', {
    # A: two dilutions that agree; B: two dilutions that do not; one well each
    samples <- data.frame(name = c('A', 'A', 'B', 'B'), dilution = c(2, 4, 2, 4), od = c(0.4, 0.2, 0.4, 0.3))
    r <- calculate(run_data(samples = samples), 'LRM', linear = TRUE)

    by_sample <- assess_samples(r$result, r$calibration_range, group_vars = 'sample.name')
    expect_equal(by_sample$samples$sample.name, c('A', 'B'))
    expect_equal(by_sample$samples$n, c(2, 2))
    expect_equal(by_sample$samples$min, c(40, 40))
    # dilutions are compared within the groups even when they are averaged together
    expect_equal(nrow(by_sample$dilution), 4)
    expect_match(by_sample$samples$flag[2], 'Dilution non-linear', fixed = TRUE)
    # one well at each dilution: these wells are not replicates of each other
    expect_false(grepl('High CV', by_sample$samples$flag[2], fixed = TRUE))
    expect_equal(by_sample$samples$cv.status, c('not_assessable', 'not_assessable'))
    expect_true(all(is.na(by_sample$samples$cv)))
    expect_equal(by_sample$samples$flag[1], 'OK')
    expect_equal(vapply(by_sample$warnings, function(m) m$key, ''), 'quality.warn_dilution')

    by_dilution <- assess_samples(r$result, r$calibration_range, group_vars = c('sample.name', 'dilution'))
    expect_equal(nrow(by_dilution$samples), 4)
    expect_equal(by_dilution$samples$dilution, c(2, 4, 2, 4))
    expect_equal(nrow(by_dilution$dilution), 4)

    # without the sample name, the dilutions are still compared within each sample
    only_dilution <- assess_samples(r$result, r$calibration_range, group_vars = 'dilution')
    expect_equal(only_dilution$dilution, by_sample$dilution)
    expect_equal(only_dilution$samples$n, c(2, 2))
    expect_equal(only_dilution$samples$n.samples, c(2, 2))
    expect_equal(only_dilution$samples$linearity.status, c('nonlinear', 'nonlinear'))
    # wells of different samples at one dilution are not replicates: no CV is pooled over them
    expect_equal(only_dilution$samples$cv.status, c('not_assessable', 'not_assessable'))
    expect_true(all(is.na(only_dilution$samples$cv)))
})

test_that('the CV limit of samples near the ends of the range follows the concentration in the well', {
    samples <- data.frame(name = c('lo', 'lo', 'mid', 'mid'), dilution = c(10, 10, 1, 1),
                          od = c(0.022, 0.026, 0.40, 0.42))
    r <- calculate(run_data(samples = samples), 'LRM', linear = TRUE)
    s <- assess_samples(r$result, r$calibration_range, qc_criteria(sample_cv = 10, sample_cv_edge = 30),
                        group_vars = 'sample.name')$samples
    expect_equal(s$cv.limit, c(30, 10))
})

test_that('quality controls without a code are grouped by their nominal concentration', {
    qc <- data.frame(id = c('QC-L', NA, NA, NA), nominal = c(4, 4, 40, 40), od = 0.02 * c(4, 4, 40, 40))
    data <- run_data(qc = qc)
    data$id[data$type == 'QC'] <- qc$id
    r <- calculate(data, 'LRM', linear = TRUE)
    lv <- r$quality$qc$levels
    expect_equal(lv$id, c('QC-L', 'QC 4', 'QC 40'))
    expect_equal(lv$n, c(1, 1, 2))
    expect_true(r$quality$qc$accepted)
    expect_false(anyNA(quality_tables(r$quality)$qc))
})

test_that('the table of the replicates shows the precision of each set against its limit', {
    samples <- data.frame(name = c('A', 'A', 'B', 'B', 'C'), dilution = c(2, 2, 2, 2, 1),
                          od = c(0.20, 0.21, 0.20, 0.30, 0.2))
    a <- assess_samples(calculate(run_data(samples = samples), 'LRM', linear = TRUE)$result)
    for (lang in supported_languages()) {
        tab <- quality_tables(a, lang)$samples
        expect_equal(names(tab), vapply(unname(c('col.sample', 'col.df', 'col.count', 'col.n_quant', 'col.mean',
                                          'col.sd', 'col.cv', 'col.cv_limit', 'col.precision')), tr, '',
                                        lang = lang, USE.NAMES = FALSE),
                     info = lang)
        expect_equal(tab[[ncol(tab)]], c(tr('flag.ok', lang), tr('flag.high_cv', lang),
                                         tr('value.not_assessable', lang)), info = lang)
    }
    # the rounding chosen by the user applies to the concentrations
    tab <- quality_tables(a, 'en', rounding = list(fun = round, par = 0))$samples
    expect_equal(tab$Mean, as.character(round(a$samples$mean)))
})

# Standards y = 0.02 x, in duplicate, and the samples given (see run_data())
inclusion_run <- function(od, dilution = 1, name = 'A', ...) {
    calculate(run_data(samples = data.frame(name = name, dilution = dilution, od = od)), 'LRM', linear = TRUE, ...)
}

test_that('the options do not change the result of a duplicate with one well at the background', {
    plain <- inclusion_run(c(0.2, 0))
    for (args in list(list(substitution = 'fixed'), list(extrapolate = 'below'),
                      list(substitution = 'fixed', extrapolate = 'below'))) {
        s <- do.call(inclusion_run, c(list(c(0.2, 0)), args))$quality$samples
        expect_equal(s$n, 2)
        expect_equal(s$n.quantified, 1)
        expect_equal(s$n.included, 1)
        expect_equal(s$mean, 10)
        expect_true(is.na(s$cv))
        expect_equal(s$cv.status, 'not_assessable')
        expect_equal(s$cv.limit, plain$quality$samples$cv.limit)
    }
    r <- inclusion_run(c(0.2, 0), substitution = 'fixed')
    expect_equal(r$result$included, c(TRUE, FALSE))
    expect_equal(r$result$value.source, c('Interpolated', 'Substituted'))
    expect_match(message_text(r$notes), 'One usable replicate in 1 replicate set', fixed = TRUE, all = FALSE)
    table <- quality_tables(r$quality, 'en')$samples
    expect_equal(c(table$n, table$Quantified), c(2, 1))
    expect_equal(table$Precision, 'Not assessable')
})

test_that('C.est holds every value of the wells and the result uses C only', {
    r <- inclusion_run(c(0.2, 0), substitution = 'fixed')
    expect_equal(r$result$conc.est, c(10, 0))
    expect_equal(r$result$conc, c(10, NA))
    expect_equal(r$quality$samples$mean, 10)
    expect_equal(r$quality$samples$n.quantified, 1)
    # the column is there whatever the options, with the same values as C
    plain <- inclusion_run(c(0.2, 0.22))$result
    expect_equal(plain$conc.est, plain$conc)
})

test_that('the method decides whether a single usable replicate gives a result', {
    strict <- qc_criteria(single_replicate = 'withhold')
    r <- inclusion_run(c(0.2, 0), criteria = strict)
    s <- r$quality$samples
    expect_equal(s$n.quantified, 1)
    expect_equal(s$n.included, 0)
    expect_true(is.na(s$mean))
    expect_equal(r$result$conc[1], 10)
    expect_false(any(r$result$included))
    expect_match(message_text(r$notes), 'withheld by the rule of the method', fixed = TRUE, all = FALSE)

    # a well planned as single is not a lost replicate
    single <- inclusion_run(0.2, criteria = strict)
    expect_true(single$result$included)
    expect_equal(single$quality$samples$mean, 10)
    expect_equal(single$quality$samples$cv.status, 'not_assessable')
    expect_length(Filter(function(m) identical(m$key, 'quality.warn_withheld'), single$quality$warnings), 0)

    expect_error(qc_criteria(single_replicate = 'other'), class = 'lin_error')
})

test_that('the precision is assessed within a dilution and a row shows its worst', {
    samples <- data.frame(name = 'A', dilution = c(2, 2, 4, 4), od = c(0.2, 0.21, 0.1, 0.16))
    r <- calculate(run_data(samples = samples), 'LRM', linear = TRUE)
    by_sample <- assess_samples(r$result, r$calibration_range, r$quality$criteria, 'sample.name')$samples
    by_dilution <- assess_samples(r$result, r$calibration_range, r$quality$criteria,
                                  c('sample.name', 'dilution'))$samples
    expect_equal(by_sample$cv, max(by_dilution$cv))
    expect_equal(by_sample$cv.status, 'high_cv')
    expect_equal(by_dilution$cv.status, c('ok', 'high_cv'))

    # one set assessed, the other with a single usable well
    partial <- inclusion_run(c(0.2, 0.21, 0.1, 0), dilution = c(2, 2, 4, 4))
    s <- assess_samples(partial$result, partial$calibration_range, partial$quality$criteria, 'sample.name')$samples
    expect_equal(s$cv.status, 'not_assessable')
})

test_that('dilutions are compared on the wells used in the result', {
    r <- inclusion_run(c(0.32, 0.32, 0.16, 0.16, 0, 0), dilution = c(2, 2, 4, 4, 8, 8), substitution = 'fixed')
    d <- r$quality$dilution
    expect_equal(d$dilution, c(2, 4))
    expect_true(all(d$pass))
    expect_null(r$quality$dilution_na)

    # fewer than two dilutions with used wells: not assessable, not non-linear
    lost <- inclusion_run(c(0.2, 0.2, 0, 0), dilution = c(2, 2, 4, 4), substitution = 'fixed')
    a <- assess_samples(lost$result, lost$calibration_range, lost$quality$criteria, 'sample.name')
    expect_null(a$dilution)
    expect_equal(a$dilution_na$sample.name, 'A')
    expect_false(grepl('non-linear', a$samples$flag, fixed = TRUE))
    # the table of the dilutions lists the sample as not assessable
    tab <- quality_tables(a, 'en')$dilution
    expect_equal(nrow(tab), 1)
    expect_equal(tab$Sample, 'A')
    expect_equal(tab$Accepted, 'Not assessable')
})

# Duplicates of the example of the method: 100 and 102 at 1:10, 150 and 153 at 1:40 (after the dilution)
three_operations_run <- function(...) {
    conc <- c(100, 102, 150, 153)
    dilution <- c(10, 10, 40, 40)
    data <- run_data(samples = data.frame(name = 'A', dilution = dilution, od = 0.02 * conc / dilution))
    data$sample.date <- ifelse(data$type == 'sample', '01.02.2026', NA)
    calculate(data, 'LRM', linear = TRUE, ...)
}

test_that('replicate CV, CV between dilutions and descriptive statistics are kept apart', {
    r <- three_operations_run()
    expect_equal(r$result$conc, c(100, 102, 150, 153))
    a <- assess_samples(r$result, r$calibration_range, r$quality$criteria, 'sample.name')
    s <- a$samples
    # within a dilution, after the correction for the dilution: about 1.4 % at each
    by_set <- assess_samples(r$result, r$calibration_range, r$quality$criteria)$samples
    expect_equal(by_set$cv, rep(100 * sd(c(100, 102)) / 101, 2), tolerance = 1e-6)
    expect_equal(by_set$cv.status, c('ok', 'ok'))
    expect_equal(s$cv, 100 * sd(c(100, 102)) / 101, tolerance = 1e-6)
    expect_equal(s$cv.status, 'ok')
    expect_false(grepl('High CV', s$flag, fixed = TRUE))
    # between the dilutions: the means 101 and 151.5 disagree by about 28 %
    expect_equal(unique(a$dilution$cv), 100 * sd(c(101, 151.5)) / mean(c(101, 151.5)), tolerance = 1e-6)
    expect_equal(a$dilution$deviation, c(-20, 20), tolerance = 1e-3)
    expect_equal(s$cv.dilution, unique(a$dilution$cv))
    expect_equal(s$linearity.status, 'nonlinear')
    # descriptive: the SD of the four wells is about 23 % of their mean, and is not a replicate CV
    expect_equal(s$sd / s$mean, sd(c(100, 102, 150, 153)) / mean(c(100, 102, 150, 153)))
    expect_equal(c(s$n.samples, s$n), c(1, 4))
    keys <- vapply(a$warnings, function(m) m$key, '')
    expect_true('quality.warn_dilution' %in% keys)
    expect_false('quality.warn_cv' %in% keys)
})

test_that('the replicates, the dilutions and the wells used do not depend on the grouping', {
    samples <- data.frame(name = c('A', 'A', 'B', 'B', 'A', 'A', 'B', 'B'), dilution = rep(c(2, 4), each = 4),
                          od = c(0.20, 0.21, 0.40, 0.41, 0.10, 0.105, 0.20, 0.30))
    r <- calculate(run_data(samples = samples), 'LRM', linear = TRUE,
                   criteria = qc_criteria(single_replicate = 'withhold'))
    r$result$sample.date <- '01.02.2026'
    reference <- assess_samples(r$result, r$calibration_range, r$quality$criteria)
    for (vars in list('sample.date', 'dilution', c('sample.name', 'dilution'), 'sample.name')) {
        a <- assess_samples(r$result, r$calibration_range, r$quality$criteria, vars)
        expect_equal(a$included, reference$included, info = paste(vars, collapse = '+'))
        expect_equal(a$dilution, reference$dilution, info = paste(vars, collapse = '+'))
        expect_equal(a$warnings, reference$warnings, info = paste(vars, collapse = '+'))
    }
    # only B at 1:4 has a high replicate CV; grouped by date, the row shows it, not a CV pooled over samples
    expect_equal(reference$samples$cv.status, c('ok', 'ok', 'ok', 'high_cv'))
    by_date <- assess_samples(r$result, r$calibration_range, r$quality$criteria, 'sample.date')$samples
    expect_equal(by_date$cv, max(reference$samples$cv))
    expect_equal(by_date$n.samples, 2)
    expect_equal(r$result$included, reference$included)
})

test_that('the exploratory values are assessed apart, on every value of the wells', {
    # without values beyond the result there is nothing to assess
    expect_null(assess_estimates(inclusion_run(c(0.2, 0.21))$result))

    # A at 1:2 keeps one well within the range; at 1:4 both wells are extrapolated below the range
    r <- inclusion_run(c(0.2, 0.003, 0.004, 0.0045), dilution = c(2, 2, 4, 4), extrapolate = 'below',
                       criteria = qc_criteria(single_replicate = 'withhold'))
    expect_false(any(r$result$included))
    e <- assess_estimates(r$result, r$calibration_range, r$quality$criteria)
    # every value enters, the rule of the method does not apply
    expect_equal(e$samples$n.included, c(2, 2))
    expect_equal(e$samples$sources, c('1 Interp + 1 Extrap', '2 Extrap'))
    expect_equal(nrow(e$dilution), 2)
    expect_length(e$warnings, 0)
    # the sample result has no dilution to compare
    expect_null(r$quality$dilution)
    expect_equal(nrow(quality_tables(e, 'en')$samples), 2)
    expect_equal(names(quality_tables(e, 'en')$samples)[c(4, 10)], c('With a value', 'Value sources'))
})

test_that('substituted values are counted but do not enter the exploratory statistics', {
    # A at 1:2 within the range; at 1:4 and 1:8 the wells are at the background and get 0.1 in the well
    r <- inclusion_run(c(0.2, 0.21, 0, 0, -0.01, 0), dilution = c(2, 2, 4, 4, 8, 8), extrapolate = 'below',
                       substitution = 'fixed', fixed_value = 0.1)
    expect_equal(r$result$conc.est[3:6], c(0.4, 0.4, 0.8, 0.8))
    expect_equal(r$result$value.source[3:6], rep('Substituted', 4))
    e <- assess_estimates(r$result, r$calibration_range, r$quality$criteria)
    expect_equal(e$samples$sources, c('2 Interp', '2 Subst', '2 Subst'))
    # the constant gives neither replicates without spread nor a trend across the dilutions
    expect_equal(e$samples$n.quantified, c(2, 0, 0))
    expect_true(all(is.na(e$samples$cv[2:3])))
    expect_null(e$dilution)
})

test_that('wells of a sample told apart by a preparation are separate replicate sets', {
    samples <- data.frame(name = 'A', dilution = 2, od = c(0.20, 0.21, 0.30, 0.31))
    data <- run_data(samples = samples)
    data$prep <- NA
    data$prep[data$type == 'sample'] <- c('P1', 'P1', 'P2', 'P2')
    r <- calculate(data, 'LRM', linear = TRUE)
    sets <- assess_samples(r$result, r$calibration_range, r$quality$criteria)
    expect_equal(sets$samples$prep, c('P1', 'P2'))
    expect_equal(sets$samples$cv.status, c('ok', 'ok'))
    split <- Filter(function(m) identical(m$key, 'quality.warn_split'), sets$warnings)
    expect_length(split, 1)
    expect_equal(split[[1]]$params$columns, 'prep')
    expect_match(message_text(split, 'ru'), 'prep', fixed = TRUE)
    # grouped by the name, the row has two samples and shows the worse set
    by_name <- assess_samples(r$result, r$calibration_range, r$quality$criteria, 'sample.name')$samples
    expect_equal(c(by_name$n.samples, by_name$n), c(2, 4))
    expect_equal(by_name$cv, max(sets$samples$cv))
})

test_that('exploratory values do not change the axis of the sample figure', {
    groups <- data.frame(mean = c(100, 2), sd = NA_real_)
    expect_true(LinearityApp:::sample_axis(c(100, 2), groups, 0)$log)
    expect_equal(LinearityApp:::sample_axis(c(100, 2), groups, c(0, 5000))$limits, c(2, 100))
    expect_equal(LinearityApp:::sample_axis(numeric(0), groups[0, ], c(0, 5))$limits, c(0, 5))
})

test_that('the short column names are valid in R and explained in both languages', {
    short <- unname(LinearityApp:::column_abbreviations())
    expect_identical(short, make.names(short))
    for (lang in supported_languages()) {
        legend <- LinearityApp:::abbreviations_table(short, lang)
        expect_false(any(grepl('abbr.term', legend[[2]], fixed = TRUE)), info = lang)
    }
    expect_null(LinearityApp:::abbreviations_table(c('well', 'OD')))
    expect_equal(LinearityApp:::abbreviations_text('well'), '')
    # the sample and the date need no explanation, the dilution factor does
    expect_equal(LinearityApp:::abbreviations_table(c('sample', 'date', 'DF'))[[1]], 'DF')
})

test_that('the value sources have short labels, the same in every language', {
    codes <- unlist(LinearityApp:::value_sources(), use.names = FALSE)
    res <- data.frame(value.source = codes)
    for (lang in supported_languages()) {
        expect_equal(localize_result(res, lang)$value.source, c('Interp', 'Extrap', 'Subst', 'None'), info = lang)
        expect_match(LinearityApp:::abbreviations_table('VS', lang)[[2]], 'Interp.*Extrap.*Subst.*None')
    }
    # the label of a well without an estimate is not read as a missing value
    path <- tempfile(fileext = '.csv')
    utils::write.csv(localize_result(res), path, row.names = FALSE)
    expect_false(anyNA(utils::read.csv(path)$value.source))
    # the calculation keeps the full codes
    expect_equal(inclusion_run(c(0.2, 0), substitution = 'fixed')$result$value.source, c('Interpolated', 'Substituted'))
})

test_that('a short name taken by a column of the user is not used', {
    short <- LinearityApp:::short_columns
    expect_equal(short(c('sample.name', 'sample.date', 'dilution')), c('sample', 'date', 'DF'))
    expect_equal(short(c('sample.name', 'sample.date', 'date', 'dilution')),
                 c('sample', 'sample.date', 'date', 'DF'))
    table <- data.frame(sample.name = 'A', sample = 'x', conc = 1)
    expect_equal(names(LinearityApp:::abbreviate_columns(table)), c('sample.name', 'sample', 'C'))
})

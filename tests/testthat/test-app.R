rounding_3 <- function() shiny::reactive(list(fun = signif, par = 3))

test_that('import module reads, validates and reports errors', {
    shiny::testServer(LinearityApp:::mod_import_server, args = list(lang = 'en'), {
        session$setInputs(file = list(datapath = sample_path('griess.xlsx')))
        expect_equal(nrow(session$returned$data()), nrow(load_sample('griess')))

        session$setInputs(file = list(datapath = sample_path('invalid', '05_dilution_missing.xlsx')))
        err <- tryCatch(session$returned$data(), error = identity)
        expect_s3_class(err, 'validation')
        expect_match(conditionMessage(err), 'Import error: Not all samples')
    })
})

test_that('a file without background wells is imported for the calculation without subtraction', {
    # standards and samples, no wash-buffer blank, zero calibrator or negative control (OD corrected before)
    lv <- c(1, 2, 4, 8, 16, 32)
    path <- tempfile(fileext = '.csv')
    utils::write.csv(data.frame(sample.name = c(rep(NA, 6), 'X'), type = c(rep('standard', 6), 'sample'),
                                dilution = c(rep(NA, 6), 1), conc = c(lv, NA), OD = c(0.02 * lv, 0.3)),
                     path, row.names = FALSE, na = '')
    shiny::testServer(LinearityApp:::mod_import_server, args = list(lang = 'en'), {
        session$setInputs(file = list(datapath = path, name = 'bare.csv'))
        expect_equal(nrow(session$returned$data()), 7)
        # the background is told on the Standard curve step, not on import
        expect_no_match(output$summary$html, 'nothing is subtracted', fixed = TRUE)
    })
    r <- calculate(check_input_file(utils::read.csv(path)), 'LIN')
    expect_equal(r$background$status, 'none')
    expect_equal(r$result$conc, 15, tolerance = 1e-8)
})

test_that('import errors are shown in Russian', {
    shiny::testServer(LinearityApp:::mod_import_server, args = list(lang = 'ru'), {
        session$setInputs(file = list(datapath = sample_path('invalid', '06_zero_dilution.xlsx')))
        err <- tryCatch(session$returned$data(), error = identity)
        expect_match(conditionMessage(err), tr('error.dilution_positive', 'ru'), fixed = TRUE)
        expect_match(conditionMessage(err), tr('common.import_error', 'ru', message = ''), fixed = TRUE)
    })
})

test_that('curve module recalculates when the model changes', {
    data <- shiny::reactive(load_sample('bca'))
    shiny::testServer(LinearityApp:::mod_curve_server,
                      args = list(lang = 'en', data = data, rounding = rounding_3()), {
        session$setInputs(model = 'LRM',
                          xtitle = 'Concentration', xunits = ', ng/ml', ytitle = 'OD')
        expect_equal(session$returned$result()$model, 'LRM')
        expect_equal(nrow(session$returned$coef_table()), 2)
        expect_equal(session$returned$plot_args()$xtitle, 'Concentration, ng/ml')
        # with the units chosen, the plot can be saved and no message asks for them
        expect_true(session$returned$units_ok())
        expect_match(output$save_plot_ui$html, 'shiny-download-link', fixed = TRUE)

        session$setInputs(model = 'QRM')
        expect_equal(session$returned$result()$model, 'QRM')
        expect_false(session$returned$result()$linear_scale)
        expect_equal(nrow(session$returned$coef_table()), 3)
        expect_match(output$curve$src, '^data:image/png')
        expect_match(output$resid$src, '^data:image/png')
        expect_equal(nrow(session$returned$comparison()), length(calibration_models()))

        session$setInputs(model = '4PL', weights = '1/y2')
        expect_equal(session$returned$result()$model, '4PL')
        expect_equal(session$returned$weights(), '1/y2')
        expect_equal(nrow(session$returned$coef_table()), 4)
        expect_null(output$coef_note)

        # the 5PL adds its midpoint C50, explained under the table: c is not the EC50
        session$setInputs(model = '5PL')
        expect_equal(session$returned$result()$model, '5PL')
        expect_equal(tail(session$returned$coef_table()$coef, 1), 'C50')
        expect_match(output$coef_note$html, 'so c is not the EC50', fixed = TRUE)
    })
})

test_that('the comparison of models stays when the chosen model cannot be fitted', {
    data <- load_sample('bca')
    few <- data[!(data$type == 'standard' & data$conc %in% c(0.031, 0.063)), ]
    shiny::testServer(LinearityApp:::mod_curve_server,
                      args = list(lang = 'en', data = shiny::reactive(few), rounding = rounding_3()), {
        session$setInputs(model = '5PL', weights = 'none', xtitle = 'x', xunits = '', ytitle = 'y')
        expect_error(session$returned$result(), 'At least 6')
        cmp <- session$returned$comparison()
        expect_equal(cmp$status[cmp$model == '5PL'], 'too_few_levels')
        expect_match(output$compare, 'Insufficient levels: 5 available, 6 required', fixed = TRUE)
        # the same common set as the calculation with a model that can be fitted
        session$setInputs(model = 'LRM')
        expect_equal(session$returned$comparison()$AIC,
                     compare_models(calculate(few, 'LRM')$calibration_pool)$AIC)
        expect_equal(session$returned$comparison()$n.available[1], sum(few$type == 'standard'))
        # without a usable background there is no comparison
        session$setInputs(background = character(0))
        expect_error(session$returned$comparison(), 'Comparison unavailable')
    })
})

test_that('the wells against the plan are shown in a collapsed block only when a level deviates', {
    for (case in list(list(name = 'elisa', shown = TRUE), list(name = 'bca', shown = FALSE))) {
        shiny::testServer(LinearityApp:::mod_curve_server,
                          args = list(lang = 'en', data = shiny::reactive(load_sample(case$name)),
                                      rounding = rounding_3()), {
            session$setInputs(model = 'LRM', weights = 'none', xtitle = 'x', xunits = '', ytitle = 'y')
            block <- output$wells_block
            if (case$shown) {
                expect_match(block$html, '<details class="std-points std-wells">', fixed = TRUE)
                expect_match(block$html, 'Wells deviating from the plan', fixed = TRUE)
                expect_match(output$wells, 'no OD', fixed = TRUE)
            } else {
                expect_null(block)
            }
        })
    }
})

test_that('curve module shows calculation errors as validation messages', {
    few <- synthetic_data(function(x) 0.1 * x, conc = c(1, 2, 4))
    shiny::testServer(LinearityApp:::mod_curve_server,
                      args = list(lang = 'en', data = shiny::reactive(few), rounding = rounding_3()), {
        session$setInputs(model = 'QRM')
        err <- tryCatch(session$returned$result(), error = identity)
        expect_s3_class(err, 'validation')
        expect_match(conditionMessage(err), 'Calculation error: At least 4')
    })
})

fake_curve <- function(lang = 'en', units_ok = TRUE) {
    r <- calculate(load_sample('griess'), 'LRM')
    list(result = shiny::reactive(r),
         units_ok = shiny::reactive(units_ok),
         export_lock = shiny::reactive(LinearityApp:::export_lock(units_ok, r$background$status)),
         coef_table = shiny::reactive(get_coef_ci(r$model_direct, signif, 3)),
         notes = shiny::reactive(message_text(r$notes, lang)),
         plot_args = shiny::reactive(list(xtitle = 'x', ytitle = 'y')),
         model = shiny::reactive('LRM'),
         weights = shiny::reactive('none'),
         exclusions = shiny::reactive(data.frame(key = character(0), reason = character(0))),
         comparison = shiny::reactive(compare_models(r$standard_data)),
         effect_tables = shiny::reactive(NULL))
}

test_that('results module translates flags and downloads tables', {
    shiny::testServer(LinearityApp:::mod_results_server,
                      args = list(lang = 'ru', curve = fake_curve('ru')), {
        expect_true(tr('flag.od_le_nc', 'ru') %in% session$returned$table()$RS)
        expect_false(any(c('OD.le.blank', 'OD.blk') %in% names(session$returned$table())))
    })
})

test_that('summary module shows the technical replicates of the samples and exports them', {
    shiny::testServer(LinearityApp:::mod_summary_server,
                      args = list(lang = 'en', curve = fake_curve(), rounding = rounding_3()), {
        # one row per sample at one dilution, with its precision against the limit
        out <- session$returned$table()
        expect_equal(names(out), c('Sample', 'Date', 'DF', 'n', 'Quantified', 'Mean', 'SD', 'CV, %',
                                   'CV limit, %', 'Precision'))
        # every set: those without a well within the range give the range status of their wells
        expect_equal(nrow(out), 6)
        expect_equal(sort(unique(out$Sample)), c('M0', 'M1', 'M2'))
        expect_true(all(out$Quantified[out$Sample == 'M1'] > 0))
        expect_equal(unique(out$Precision[out$Sample == 'M0']), 'No result (OD <= blank)')
        expect_equal(unique(out$Precision[out$Sample == 'M2']), 'No result (Below)')
        expect_match(output$final$html, 'Technical replicates', fixed = TRUE)
        expect_false(grepl('Not shown', output$final$html, fixed = TRUE))
        expect_match(output$final_replicates, 'No result (OD &lt;= blank)', fixed = TRUE)
        # the assessment keeps every set
        expect_equal(nrow(session$returned$assessment()$samples), 6)
        # every sample at one dilution: no sub-tab of the dilutions, the design says why
        expect_false(grepl('final_dilution', output$final$html, fixed = TRUE))
        expect_match(output$final$html, html_escape(tr('summary.design_no_dilutions', 'en')), fixed = TRUE)
        # no quality controls on this plate: no tab for them
        expect_false(design()$qc)

        # the infographics show the replicate sets
        expect_match(output$infographics$html, 'stat-tile', fixed = TRUE)
        expect_match(output$infographics$html, 'groups_plot', fixed = TRUE)
        expect_match(output$groups_plot$src, '^data:image/png')
        expect_match(output$infographics$html, '4 of 12 sample wells quantified', fixed = TRUE)
        # every infographic explains itself in a tooltip
        for (key in c('samples.quant_help', 'samples.figure_help', 'samples.qc_help')) {
            expect_match(output$infographics$html, html_escape(tr(key, 'en')), fixed = TRUE)
        }

        # without values beyond the sample result there is no exploratory tab
        expect_null(estimates())
        path <- output$download
        expect_equal(readxl::excel_sheets(path), 'Replicates (C)')
        exported <- readxl::read_excel(path, sheet = 'Replicates (C)')
        expect_equal(names(exported), names(out))
        # the sets without a result are exported with the reason
        expect_equal(exported$Precision, out$Precision)
    })
})

test_that('summary module adds the exploratory values when the wells have values beyond the result', {
    curve <- fake_curve()
    r <- calculate(load_sample('griess'), 'LRM', extrapolate = c('below', 'above'))
    curve$result <- shiny::reactive(r)
    shiny::testServer(LinearityApp:::mod_summary_server,
                      args = list(lang = 'en', curve = curve, rounding = rounding_3()), {
        e <- estimates()
        expect_false(is.null(e))
        expect_equal(e$samples$sources[e$samples$sample.name == 'M2'], c('2 Extrap', '2 Extrap'))
        # the sample result keeps only the interpolated wells
        expect_equal(sum(session$returned$table()$Quantified), 4)
        expect_match(output$estimates$html, 'Technical replicates', fixed = TRUE)
        expect_match(output$estimates_replicates, 'Extrap', fixed = TRUE)
        # the sets without any value (M0) are listed with the reason here too
        expect_match(output$estimates_replicates, 'No value', fixed = TRUE)
        path <- output$download
        expect_equal(readxl::excel_sheets(path), c('Replicates (C)', 'Replicates (C.est)'))
        est <- readxl::read_excel(path, sheet = 'Replicates (C.est)')
        expect_equal(est$Sample, c('M0', 'M1', 'M2', 'M0', 'M1', 'M2'))
        expect_true(all(startsWith(est$Precision[est$Sample == 'M0'], 'No value')))
    })
})

test_that('summary module shows the deviations of the dilutions collapsed under their agreement', {
    curve <- fake_curve()
    r <- calculate(load_sample('bca'), 'QRM')
    curve$result <- shiny::reactive(r)
    shiny::testServer(LinearityApp:::mod_summary_server,
                      args = list(lang = 'en', curve = curve, rounding = rounding_3()), {
        html <- output$final$html
        # replicates and dilutions in the design: a sub-tab for each
        expect_match(html, 'final_view', fixed = TRUE)
        expect_match(html, 'Technical replicates', fixed = TRUE)
        expect_match(html, 'Agreement between sample dilutions', fixed = TRUE)
        expect_false(grepl('summary.design', html, fixed = TRUE))
        # the deviations follow in a block collapsed by default
        expect_match(html, '<details class="std-points">', fixed = TRUE)
        expect_match(html, 'Deviations of dilutions', fixed = TRUE)
        expect_match(output$final_dilution, 'CV.between', fixed = TRUE)
        expect_false(grepl('Deviation', output$final_dilution, fixed = TRUE))
        expect_match(output$final_dilution_detail, 'Mean of replicates', fixed = TRUE)
        tabs <- session$returned$tables()
        expect_equal(nrow(tabs$dilution), 4)
        expect_equal(nrow(tabs$dilution_detail), 8)
        expect_equal(readxl::excel_sheets(output$download),
                     c('Replicates (C)', 'Dilutions (C)', 'Dilution deviations (C)'))
    })
})

test_that('the additional columns with one value per sample can be hidden on the summary page', {
    sets <- data.frame(id = c('S1', 'S1', 'S2', 'S2'), sample.name = c('A', 'A', 'B', 'B'), sample.date = NA,
                       note = c('x', 'x', 'y', 'y'), plate = c('P1', 'P2', 'P1', 'P1'), empty = NA,
                       dilution = c(2, 4, 2, 4), n = 2, mean = 1)
    # a note on the sample can be hidden; a plate differing within a sample tells its rows apart; the
    # columns of the format and the empty ones are not offered
    expect_equal(LinearityApp:::hideable_columns(sets), list(hideable = 'note', fixed = 'plate'))
    expect_null(LinearityApp:::hideable_columns(sets[c('id', 'sample.name', 'dilution', 'n', 'mean')]))
    # without the name and date of a sample, every additional column tells the rows apart
    expect_equal(LinearityApp:::hideable_columns(sets[c('note', 'dilution', 'n', 'mean')]),
                 list(hideable = character(0), fixed = 'note'))

    curve <- fake_curve()
    data <- load_sample('bca')
    data$note <- ifelse(data$type == 'sample', paste('note', data$sample.name), NA)
    r <- calculate(data, 'QRM')
    curve$result <- shiny::reactive(r)
    shiny::testServer(LinearityApp:::mod_summary_server,
                      args = list(lang = 'en', curve = curve, rounding = rounding_3()), {
        expect_equal(output$has_columns, 'TRUE')
        expect_match(output$final_replicates, '> note </th>', fixed = TRUE)
        expect_match(output$final_dilution, '> note </th>', fixed = TRUE)
        session$setInputs(columns = character(0))
        # left out of every table on the page and of the download
        for (out in c(output$final_replicates, output$final_dilution, output$final_dilution_detail)) {
            expect_false(grepl('> note </th>', out, fixed = TRUE))
        }
        path <- output$download
        for (sheet in readxl::excel_sheets(path)) expect_false('note' %in% names(readxl::read_excel(path, sheet)))
        # the report keeps it, and the dilutions are still assessed per sample
        tabs <- session$returned$tables()
        expect_true('note' %in% names(tabs$replicates))
        expect_equal(nrow(tabs$dilution), 4)
        # ticked again: shown again
        session$setInputs(columns = 'note')
        expect_match(output$final_replicates, '> note </th>', fixed = TRUE)
    })

    # the infographics leave a hidden column out of the labels only: the groups stay the same
    a <- assess_samples(r$result, r$calibration_range, r$quality$criteria)
    cols <- technical_columns(r$result)
    shown <- sample_figure_data(r$result, a$samples, cols, a$included)
    hidden <- sample_figure_data(r$result, a$samples, cols, a$included, hide = 'note')
    expect_true(all(grepl('note', levels(shown$groups$label), fixed = TRUE)))
    expect_false(any(grepl('note', levels(hidden$groups$label), fixed = TRUE)))
    expect_equal(nlevels(hidden$groups$label), nlevels(shown$groups$label))
    expect_equal(as.integer(hidden$wells$label), as.integer(shown$wells$label))
    samples_of <- function(hide) levels(ggplot2::ggplot_build(plot_dilution_linearity(a$dilution, hide = hide))$plot$data$sample)
    expect_true(all(grepl('note', samples_of(NULL), fixed = TRUE)))
    expect_false(any(grepl('note', samples_of('note'), fixed = TRUE)))
    expect_equal(length(samples_of('note')), length(samples_of(NULL)))
})

test_that('a sample planned at several dilutions is listed among them, also without values', {
    # A: one dilution in range, the other below it; B: no well in range at any dilution
    samples <- data.frame(name = c('A', 'A', 'B', 'B'), dilution = c(2, 4, 2, 4), od = c(0.2, 0.001, 0.001, 0.001))
    data <- check_assay(normalize_table(rbind(
        data.frame(type = 'standard', sample.name = NA, dilution = NA, conc = rep(c(1, 2, 4, 8, 16, 32, 64), 2),
                   OD = rep(0.02 * c(1, 2, 4, 8, 16, 32, 64), 2) + 0.05),
        data.frame(type = 'blank', sample.name = NA, dilution = NA, conc = NA, OD = c(0.05, 0.05)),
        data.frame(type = 'sample', sample.name = samples$name, dilution = samples$dilution, conc = NA,
                   OD = samples$od + 0.05))))
    r <- calculate(data, 'LRM', linear = TRUE)
    a <- assess_samples(r$result, r$calibration_range, r$quality$criteria)
    expect_equal(sort(a$dilution_na$sample.name), c('A', 'B'))
    tabs <- LinearityApp:::sample_tables(a, r$quality$criteria, 'en')
    # every set is listed: those without a value with the reason
    expect_equal(tabs$replicates$Sample, c('A', 'A', 'B', 'B'))
    expect_equal(tabs$replicates$Precision[-1], rep('No result (Below)', 3))
    # A with a single dilution with a value; B, planned at two dilutions, without any value says why
    expect_equal(tabs$dilution$Sample, c('A', 'B'))
    expect_equal(tabs$dilution$Accepted, c('Not assessable', 'No result (Below)'))
    # both measured at two dilutions, none compared: told apart from a sample measured at one dilution
    expect_equal(tabs$dilution[['Measured dilutions']], c('2–4 (2)', '2–4 (2)'))
    expect_equal(tabs$dilution[['Compared dilutions']], c('0', '0'))
    # every dilution in the details: those without a value with the reason
    expect_equal(tabs$dilution_detail$Sample, c('A', 'A', 'B', 'B'))
    expect_equal(tabs$dilution_detail$DF, c('2', '4', '2', '4'))
    expect_equal(tabs$dilution_detail[[ncol(tabs$dilution_detail)]],
                 c('', rep('No result (Below)', 3)))
    expect_null(tabs$hidden)
    # no set with a value: the sets and the dilutions are still listed with the reason
    none <- LinearityApp:::sample_tables(assess_samples(r$result[r$result$sample.name == 'B', ]),
                                         r$quality$criteria, 'en')
    expect_equal(nrow(none$replicates), 2)
    expect_equal(none$dilution$Accepted, 'No result (Below)')
    expect_equal(none$dilution[['Compared dilutions']], '0')
    expect_equal(none$dilution_detail$DF, c('2', '4'))
    # grouped without the dilution: the dilutions measured are still listed, each with the reason
    grouped <- assess_samples(r$result, r$calibration_range, r$quality$criteria, 'sample.name')
    expect_false('dilution' %in% names(grouped$samples))
    g <- LinearityApp:::sample_tables(grouped, r$quality$criteria, 'en')
    expect_equal(g$dilution[['Measured dilutions']], c('2–4 (2)', '2–4 (2)'))
    expect_equal(paste(g$dilution_detail$Sample, g$dilution_detail$DF), c('A 2', 'A 4', 'B 2', 'B 4'))
    expect_equal(g$dilution_detail[[ncol(g$dilution_detail)]], c('', rep('No result (Below)', 3)))
    # highlighted for the page: the reason is escaped
    marked <- LinearityApp:::sample_tables(a, r$quality$criteria, 'en', highlight = TRUE)
    expect_match(marked$dilution[[ncol(marked$dilution)]][2], 'No result (Below)', fixed = TRUE)
})

test_that('a dilution without a value stays in the summary and its export', {
    # A: three dilutions, the strongest below the range; B: measured, no well within the range
    samples <- data.frame(name = rep(c('A', 'A', 'A', 'B'), each = 2), dilution = rep(c(2, 4, 8, 2), each = 2),
                          od = rep(c(0.4, 0.2, 0.001, 0.001), each = 2))
    data <- check_assay(normalize_table(rbind(
        data.frame(type = 'standard', sample.name = NA, dilution = NA, conc = rep(c(1, 2, 4, 8, 16, 32, 64), 2),
                   OD = rep(0.02 * c(1, 2, 4, 8, 16, 32, 64), 2) + 0.05),
        data.frame(type = 'blank', sample.name = NA, dilution = NA, conc = NA, OD = c(0.05, 0.05)),
        data.frame(type = 'sample', sample.name = samples$name, dilution = samples$dilution, conc = NA,
                   OD = samples$od + 0.05))))
    r <- calculate(data, 'LRM', linear = TRUE)
    a <- assess_samples(r$result, r$calibration_range, r$quality$criteria)
    tabs <- LinearityApp:::sample_tables(a, r$quality$criteria, 'en')
    expect_equal(paste(tabs$replicates$Sample, tabs$replicates$DF), c('A 2', 'A 4', 'A 8', 'B 2'))
    expect_equal(tabs$replicates$Precision[3:4], rep('No result (Below)', 2))
    # the dilutions compared are those with a value; the third is measured and listed with the reason
    expect_equal(tabs$dilution[['Measured dilutions']], '2–8 (3)')
    expect_equal(tabs$dilution[['Compared dilutions']], '2')
    detail <- tabs$dilution_detail
    expect_equal(detail$DF, c('2', '4', '8'))
    expect_equal(detail[[3]], c('2', '2', '2'))
    expect_equal(detail[[4]], c('2', '2', '0'))
    expect_equal(detail[[ncol(detail)]][3], 'No result (Below)')
    expect_true(all(nzchar(detail[[ncol(detail)]][1:2])))
    ru <- LinearityApp:::sample_tables(a, r$quality$criteria, 'ru')
    expect_equal(ru$replicates[[ncol(ru$replicates)]][4], 'Нет результата (Ниже)')
})

test_that('download modules write files', {
    shiny::testServer(LinearityApp:::mod_template_server, args = list(lang = 'en'), {
        session$setInputs(start = 100, step = 3, levels = 5, replicates = 2, samples = 4, export = 'long')
        path <- output$download
        long <- read_table(path)
        expect_equal(nrow(long), 2 * 6 + 4)
        expect_equal(names(long), c('well', 'sample.name', 'sample.date', 'type', 'dilution', 'conc', 'OD'))
    })

    summary <- list(table = shiny::reactive(NULL), assessment = shiny::reactive(NULL))
    shiny::testServer(LinearityApp:::mod_report_server,
                      args = list(lang = 'en', curve = fake_curve(), summary = summary), {
        session$setInputs(title = 'Test', type = 'detailed')
        expect_true(file.exists(output$download))
        expect_match(output$preview$html, 'Quality of the run', fixed = TRUE)
        session$setInputs(type = 'short')
        expect_false(grepl('Quality of the run', output$preview$html, fixed = TRUE))
        # the date from the calendar, the operator and the plate go to the report and its file name
        session$setInputs(date = as.Date('2026-03-05'), operator = 'Operator A', plate = 'Plate 3')
        expect_match(output$preview$html, '05.03.2026', fixed = TRUE)
        expect_match(output$preview$html, 'Operator: [[:space:]]*<strong>Operator A</strong>')
        expect_match(output$preview$html, 'Plate: [[:space:]]*<strong>Plate 3</strong>')
        expect_match(basename(output$download), '^2026-03-05_report_short')
    })
})

test_that('the report module exports the report as PDF and all the tables in one workbook', {
    curve <- fake_curve()
    curve$analyte <- shiny::reactive('IL 6/total')
    summary <- list(table = shiny::reactive(NULL), assessment = shiny::reactive(NULL))
    tables <- list(shiny::reactive(list(LinearityApp:::table_sheet('Imported data', data.frame(x = 1:3)))),
                   shiny::reactive(list(LinearityApp:::table_sheet('Legend', data.frame(a = 'C', b = 'conc')),
                                        LinearityApp:::table_sheet('Results', data.frame(C = c(1.5, 2)), TRUE))),
                   shiny::reactive(stop('not calculated')))
    shiny::testServer(LinearityApp:::mod_report_server,
                      args = list(lang = 'en', curve = curve, summary = summary, sheets = tables), {
        session$setInputs(date = as.Date('2026-03-05'), type = 'short')
        expect_match(output$preview$html,
                     '<td>[[:space:]]*<strong>Analyte</strong>[[:space:]]*</td>[[:space:]]*<td>IL 6/total</td>')
        pdf <- output$download_pdf
        expect_equal(basename(pdf), '2026-03-05_IL_6-total_report_short.pdf')
        expect_identical(readBin(pdf, 'raw', 4), charToRaw('%PDF'))
        xlsx <- output$download_tables
        expect_equal(basename(xlsx), '2026-03-05_IL_6-total_tables.xlsx')
        # in the order of the steps, the legend last; a step that fails gives no sheet
        expect_equal(openxlsx::getSheetNames(xlsx), c('Imported data', 'Results', 'Legend'))
    })
})

test_that('the report module gives the units, the status of the calibration and the tables of C.est', {
    curve <- fake_curve()
    r <- shiny::isolate(curve$result())
    curve$units <- shiny::reactive('nM')
    criteria <- r$quality$criteria
    summary <- list(table = shiny::reactive(sample_tables(assess_samples(r$result, r$calibration_range, criteria),
                                                          criteria, 'en')$replicates),
                    tables = shiny::reactive(NULL),
                    estimates = shiny::reactive(sample_tables(assess_estimates(r$result, r$calibration_range, criteria),
                                                              criteria, 'en')),
                    assessment = shiny::reactive(NULL))
    shiny::testServer(LinearityApp:::mod_report_server,
                      args = list(lang = 'en', curve = curve, summary = summary), {
        html <- output$preview$html
        # the first page: the diagnostics with the units and the status of the run and of the calibration
        expect_false(grepl('<th>Criterion</th>', html, fixed = TRUE))
        expect_false(grepl('Run diagnostics', html, fixed = TRUE))
        expect_match(html, '<strong>Units</strong>[[:space:]]*</td>[[:space:]]*<td>nM</td>')
        expect_match(html, '<strong>Calibration</strong>[[:space:]]*</td>[[:space:]]*<td>[[:space:]]*<strong style="color: #[0-9A-F]{6}">(Passed|Failed)</strong>')
        expect_match(html, '<strong>Quality controls</strong>[[:space:]]*</td>[[:space:]]*<td>Not in the design</td>')
        expect_match(html, '<hr/>', fixed = TRUE)
        expect_match(html, 'Extrapolation (C.est): ', fixed = TRUE)
        expect_match(html, 'Lack-of-fit: ', fixed = TRUE)
        expect_match(html, '<div class="report-caption">Exploratory values (C.est)</div>', fixed = TRUE)
        # the criteria only with a custom type of analysis
        expect_false(grepl('Acceptance criteria: Custom', html, fixed = TRUE))
        expect_match(html, 'Exploratory values (C.est)', fixed = TRUE)
        tables <- Filter(function(b) b$type == 'table', session$returned())
        expect_false(any(vapply(tables, function(b) all(c('C', 'C.est') %in% names(b$data)), TRUE)))
        expect_true(file.exists(output$download))
    })
    shiny::testServer(LinearityApp:::mod_report_server,
                      args = list(lang = 'en', curve = curve, summary = summary,
                                  criteria_type = shiny::reactive('custom')), {
        expect_match(output$preview$html, 'Acceptance criteria: Custom', fixed = TRUE)
    })
})

test_that('rounding module switches defaults', {
    shiny::testServer(LinearityApp:::mod_rounding_server, {
        session$setInputs(fun = 'signif', par = 4)
        expect_identical(session$returned()$fun, signif)
        session$setInputs(fun = 'round', par = 2)
        expect_identical(session$returned()$fun, round)
    })
})

test_that('UI is built in every language and the language comes from the URL', {
    for (lang in supported_languages()) {
        ui <- LinearityApp:::app_ui(list(QUERY_STRING = paste0('?lang=', lang)))
        html <- as.character(ui)
        expect_match(html, tr('tab.results', lang), fixed = TRUE)
        expect_match(html, 'language_selector', fixed = TRUE)
        # The button that folds the parameters has its texts in the language of the page
        head <- paste(htmltools::renderTags(ui)$head, collapse = '\n')
        expect_match(head, 'sidebar-toggle.js', fixed = TRUE)
        # The logo is in the navbar and on the browser tab
        expect_match(html, 'class="app-mark" src="linapp/logo.svg', fixed = TRUE)
        expect_match(head, 'rel="icon"', fixed = TRUE)
        expect_match(head, paste0('data-show="', tr('sidebar.show', lang), '"'), fixed = TRUE)
        # The menu Help opens the user guide of the site in a new tab: the analysis stays on the page
        expect_match(html, '<a class="dropdown-item" target="_blank"[^>]*/articles/user-guide.html"')
        expect_match(html, tr('tab.manual', lang), fixed = TRUE)
    }
    expect_equal(LinearityApp:::request_lang(list(QUERY_STRING = '?lang=ru')), 'ru')
    expect_equal(LinearityApp:::request_lang(list(QUERY_STRING = '?lang=xx')), 'en')
    expect_equal(LinearityApp:::request_lang(list(), default = 'ru'), 'ru')
    expect_s3_class(run_app(lang = 'ru'), 'shiny.appobj')
})

test_that('the page is built once per language', {
    ui <- LinearityApp:::cached_ui(default_lang = 'ru')
    ru <- ui(list(QUERY_STRING = ''))
    expect_identical(ui(list(QUERY_STRING = '?lang=ru')), ru)
    expect_match(as.character(ru), tr('tab.results', 'ru'), fixed = TRUE)
    en <- ui(list(QUERY_STRING = '?lang=en'))
    expect_match(as.character(en), tr('tab.results', 'en'), fixed = TRUE)
    expect_identical(ui(list(QUERY_STRING = '?lang=en')), en)
})

test_that('unit choices use the micro sign', {
    units <- LinearityApp:::unit_choices('en')
    expect_equal(units[['ug/ml']], ', μg/ml')
    expect_equal(units[['uM']], ', μM')
    expect_equal(names(LinearityApp:::unit_choices('ru'))[1], tr('curve.unit_none', 'ru'))
})

test_that('server takes the language from the page URL', {
    langs <- character(0)
    local_mocked_bindings(mod_template_server = function(id, lang, ...) {
        langs <<- c(langs, lang)
        list(by = NULL)
    })
    local_mocked_bindings(
        mod_import_server = function(...) list(data = NULL), mod_rounding_server = function(...) NULL,
        mod_curve_server = function(...) NULL, mod_results_server = function(...) NULL,
        mod_summary_server = function(...) NULL, mod_report_server = function(...) NULL,
        mod_criteria_server = function(...) NULL,
        mod_quant_options_server = function(...) NULL
    )
    fake_session <- function(search) list(clientData = list(url_search = search))
    LinearityApp:::app_server(list(), list(), fake_session('?lang=ru'))
    LinearityApp:::app_server(list(), list(), fake_session(''), default_lang = 'ru')
    LinearityApp:::app_server(list(), list(), fake_session(''))
    expect_equal(langs, c('ru', 'ru', 'en'))
})

test_that('import module reads plate workbooks and shows problems', {
    shiny::testServer(LinearityApp:::mod_import_server, args = list(lang = 'en'), {
        session$setInputs(file = list(datapath = sample_path('bca_plate.xlsx')))
        expect_true('well' %in% names(session$returned$data()))
        expect_null(output$problems)
        expect_null(output$empty)
        expect_match(output$table, 'A1', fixed = TRUE)
        expect_match(output$table, 'A1 .*B1 .*A2 ')
        expect_match(output$plate$html, 'well-standard', fixed = TRUE)
        expect_match(output$summary$html, 'stat-tile', fixed = TRUE)
        # the fill of the plate map: the modes the data allow, sample.date is not one
        expect_match(output$plate_fill_ui$html, 'value="sample_dilution"', fixed = TRUE)
        expect_false(grepl('sample.date', output$plate_fill_ui$html, fixed = TRUE))
        session$setInputs(plate_fill = 'dilution')
        expect_match(output$plate$html, 'well-none', fixed = TRUE)
        expect_false(grepl('well-standard', output$plate$html, fixed = TRUE))

        session$setInputs(file = list(datapath = sample_path('invalid', '05_dilution_missing.xlsx')))
        expect_match(output$problems$html, 'Problems found in the file', fixed = TRUE)
        expect_match(output$problems_table, 'Not all samples have dilution factors specified', fixed = TRUE)
        expect_match(output$problems_table, 'rows 26', fixed = TRUE)
    })
})

test_that('no data are loaded before the type of analysis is chosen', {
    type <- shiny::reactiveVal('none')
    shiny::testServer(LinearityApp:::mod_import_server, args = list(lang = 'en', type = type), {
        expect_match(output$empty$html, 'No type of analysis is chosen', fixed = TRUE)
        session$setInputs(file = list(datapath = sample_path('griess.xlsx')))
        expect_error(session$returned$data(), class = 'shiny.silent.error')
        # the file is kept: the data come once a type is chosen, and go when it is set back to none
        type('ich_m10')
        session$flushReact()
        expect_null(output$empty)
        expect_equal(nrow(session$returned$data()), nrow(load_sample('griess')))
        type('none')
        session$flushReact()
        expect_error(session$returned$data(), class = 'shiny.silent.error')
    })
    ui <- as.character(LinearityApp:::mod_import_ui('import', 'en'))
    at <- function(pattern) regexpr(pattern, ui, fixed = TRUE)[1]
    expect_lt(at('id="criteria-type"'), at('id="import-analyte"'))
    expect_lt(at('id="import-analyte"'), at('id="import-file"'))
    # the file input waits for the type of analysis and for the analyte
    shown <- paste0('data-display-if="input[&#39;criteria-type&#39;] != &#39;none&#39; &amp;&amp; ',
                    '(input[&#39;import-analyte&#39;]')
    expect_match(ui, shown, fixed = TRUE)
    expect_match(ui, 'data-value="criteria"', fixed = TRUE)
})

test_that('the analyte is required to load a file and is passed on trimmed', {
    type <- shiny::reactiveVal('ich_m10')
    shiny::testServer(LinearityApp:::mod_import_server, args = list(lang = 'en', type = type), {
        expect_match(output$empty$html, 'No analyte is given', fixed = TRUE)
        expect_equal(session$returned$analyte(), '')
        session$setInputs(analyte = '  IL-6 ')
        expect_equal(session$returned$analyte(), 'IL-6')
        expect_match(output$empty$html, 'No file loaded yet', fixed = TRUE)
        expect_length(Filter(Negate(is.null), session$returned$sheets()), 0)
        session$setInputs(file = list(datapath = sample_path('griess.xlsx'), name = 'griess.xlsx'))
        sheets <- Filter(Negate(is.null), session$returned$sheets())
        expect_equal(vapply(sheets, `[[`, '', 'name'), 'Imported data')
        expect_equal(nrow(sheets[[1]]$data), nrow(load_sample('griess')))
        # cleared after the file is loaded: the data are kept (the exports are locked, see export_lock())
        session$setInputs(analyte = ' ')
        expect_equal(session$returned$analyte(), '')
        expect_equal(nrow(session$returned$data()), nrow(load_sample('griess')))
    })
})

test_that('imported wells are listed in the filling order', {
    by <- shiny::reactiveVal('row')
    shiny::testServer(LinearityApp:::mod_import_server, args = list(lang = 'en', by = by), {
        session$setInputs(file = list(datapath = sample_path('bca_plate.xlsx')))
        expect_match(output$table, 'A1 .*A2 .*A3 .*B1 ')
        by('column')
        session$flushReact()
        expect_match(output$table, 'A1 .*B1 .*C1 .*A2 ')
    })
})

test_that('template module downloads plate maps', {
    shiny::testServer(LinearityApp:::mod_template_server, args = list(lang = 'ru'), {
        session$setInputs(size = '96', by = 'column', position = 'before', export = 'maps',
                          start = 100, step = 2, levels = 7, replicates = 2, samples = 10)
        path <- output$download
        expect_true(LinearityApp:::is_plate_maps_workbook(path))
        expect_true(all(c('type', 'conc', 'OD', 'sample.name') %in% readxl::excel_sheets(path)))
        expect_match(output$plate$html, '>S7<', fixed = TRUE)
        expect_match(output$plate$html, 'editable', fixed = TRUE)
        expect_match(output$standards, '<td> 1.56 </td>', fixed = TRUE)
        expect_equal(session$returned$conc()[7], 1.56)
    })
})

test_that('template layout follows the parameters and is edited by the user', {
    shiny::testServer(LinearityApp:::mod_template_server, args = list(lang = 'en'), {
        session$setInputs(size = '96', by = 'row', position = 'after',
                          start = 100, step = 2, levels = 7, replicates = 2, samples = 10)
        grid <- session$returned$layout()
        expect_equal(unname(grid['A', 1:10]), paste0('X', 1:10))
        expect_equal(unname(grid['B', 1:8]), c(paste0('S', 1:7), 'B'))

        session$setInputs(edit = list(action = 'sample', wells = list('H11', 'H12'), nonce = 1))
        expect_equal(unname(session$returned$layout()['H', 11:12]), c('X11', 'X12'))
        # the browser receives the new number of samples; it does not change the layout
        session$setInputs(samples = 12)
        expect_equal(LinearityApp:::count_samples(session$returned$layout()), 12)
        expect_equal(session$returned$layout()[['H', 12]], 'X12')

        session$setInputs(edit = list(action = 'blank', wells = list('A1'), nonce = 2))
        grid <- session$returned$layout()
        expect_equal(grid[['A', 1]], 'B')
        expect_equal(unname(grid['A', 2:10]), paste0('X', 1:9))
        # a calibrator without its level is refused
        session$setInputs(edit = list(action = 'standard', wells = list('D1'), nonce = 3))
        expect_true(is.na(session$returned$layout()[['D', 1]]))

        # the number of samples changes the edited layout instead of discarding it
        session$setInputs(samples = 11)
        expect_equal(LinearityApp:::count_samples(session$returned$layout()), 11)
        session$setInputs(samples = 10)
        grid <- session$returned$layout()
        expect_equal(grid[['A', 1]], 'B')
        expect_equal(LinearityApp:::count_samples(grid), 10)
        expect_equal(grid[['H', 11]], 'X10')
        expect_true(is.na(grid[['H', 12]]))

        # a new start concentration keeps the edits, a new structure discards them
        session$setInputs(start = 50)
        expect_equal(session$returned$layout()[['A', 1]], 'B')
        session$setInputs(levels = 6)
        expect_equal(session$returned$layout()[['A', 1]], 'X1')

        session$setInputs(edit = list(action = 'empty', wells = list('A1'), nonce = 4))
        expect_true(is.na(session$returned$layout()[['A', 1]]))
        session$setInputs(reset = 1)
        expect_equal(session$returned$layout()[['A', 1]], 'X1')

        session$setInputs(export = 'long')
        path <- output$download
        expect_equal(sum(read_table(path)$type == 'sample'), 10)
    })
})

test_that('quality controls are added to the template by level', {
    shiny::testServer(LinearityApp:::mod_template_server, args = list(lang = 'en'), {
        session$setInputs(size = '96', by = 'column', position = 'before',
                          start = 100, step = 2, levels = 7, replicates = 2, samples = 10, qc_levels = 0)
        expect_null(output$qc_tool)
        session$setInputs(edit = list(action = 'qc', wells = list('A5'), level = '1', nonce = 1))
        expect_true(is.na(session$returned$layout()[['A', 5]]))

        session$setInputs(qc_levels = 2, qc_conc_1 = 5, qc_conc_2 = NA)
        expect_match(output$qc_tool$html, 'data-level-for="qc"', fixed = TRUE)
        expect_match(output$qc_inputs$html, 'Nominal concentrations', fixed = TRUE)
        expect_match(output$qc_inputs$html, '>QC2:</label>', fixed = TRUE)
        expect_match(output$qc_table, '<td> X </td>', fixed = TRUE)
        session$setInputs(edit = list(action = 'qc', wells = list('A5', 'B5'), level = '1', nonce = 2))
        session$setInputs(edit = list(action = 'qc', wells = list('C5'), level = '2', nonce = 3))
        grid <- session$returned$layout()
        expect_equal(unname(grid[1:3, 5]), c('QC1', 'QC1', 'QC2'))
        expect_equal(session$returned$qc_conc(), c(5, NA))

        session$setInputs(export = 'long')
        long <- read_table(output$download)
        expect_equal(long$conc[long$type == 'QC'], c(5, 5, NA))

        session$setInputs(qc_levels = 1)
        expect_true(is.na(session$returned$layout()[['C', 5]]))
        expect_equal(session$returned$layout()[['A', 5]], 'QC1')
    })
})

test_that('template layout is shifted along the filling direction', {
    shiny::testServer(LinearityApp:::mod_template_server, args = list(lang = 'en'), {
        session$setInputs(size = '96', by = 'column', position = 'before',
                          start = 100, step = 2, levels = 7, replicates = 2, samples = 10)
        expect_match(output$shift$html, 'shift_right', fixed = TRUE)
        expect_match(output$shift$html, '<button[^>]*disabled[^>]*shift_left')
        session$setInputs(shift_right = 1)
        expect_equal(session$returned$layout()[['A', 2]], 'S1')
        expect_true(all(is.na(session$returned$layout()[, 1])))
        session$setInputs(shift_left = 1)
        expect_equal(session$returned$layout()[['A', 1]], 'S1')

        session$setInputs(by = 'row')
        expect_match(output$shift$html, 'shift_down', fixed = TRUE)
        session$setInputs(shift_down = 1)
        expect_equal(session$returned$layout()[['B', 1]], 'S1')
    })
})

test_that('template preview reports a plate that is too small', {
    shiny::testServer(LinearityApp:::mod_template_server, args = list(lang = 'en'), {
        session$setInputs(size = '96', start = 100, step = 2, levels = 7, replicates = 2, samples = 90)
        err <- tryCatch(output$plate, error = identity)
        expect_s3_class(err, 'validation')
        expect_match(conditionMessage(err), 'Cannot build the template', fixed = TRUE)
    })
})

test_that('plate grids and counts describe imported data', {
    d <- check_assay(read_assay(sample_path('bca_plate.xlsx')))
    grids <- LinearityApp:::data_plate_grids(d)
    expect_equal(dim(grids$codes), c(8, 12))
    expect_equal(grids$codes['A', '1'], 'S1')
    expect_equal(grids$types['A', '3'], 'sample')
    expect_equal(unname(grids$values['A', '1']), d$OD[d$well == 'A1'])
    counts <- LinearityApp:::data_counts(d)
    expect_equal(counts[['wells']], nrow(d))
    expect_gt(counts[['levels']], 0)
    expect_null(LinearityApp:::data_plate_grids(load_sample('griess')))
    expect_equal(LinearityApp:::data_counts(load_sample('griess'))[['qc']], 0)
    # samples are combinations of names, dates and additional columns, not dilutions
    expect_equal(counts[['samples']], length(unique(d$sample.name[d$type == 'sample'])))
    extra <- data.frame(type = c('sample', 'sample', 'sample', 'sample', 'standard'),
                        sample.name = c('a', 'a', 'a', 'b', NA), sample.date = NA,
                        group = c('x', 'x', 'y', 'x', NA), dilution = c(1, 2, 1, 1, NA),
                        conc = c(NA, NA, NA, NA, 1), OD = 1)
    expect_equal(LinearityApp:::data_counts(extra)[['samples']], 3)
})

test_that('the plate map is filled by dilution, sample, OD, concentration and user columns', {
    d <- data.frame(well = paste0('A', 1:6), type = c('standard', 'standard', 'blank', 'sample', 'sample', 'sample'),
                    id = c('S1', 'S2', 'B', 'X1', 'X2', 'X3'), sample.name = c(NA, NA, NA, 'a', 'a', 'b'),
                    sample.date = NA, group = c(NA, NA, NA, 'x', 'x', 'y'), dilution = c(NA, NA, NA, 1, 10, 1),
                    conc = c(100, 10, NA, NA, NA, NA), OD = c(2, 1, 0.05, 1.5, 0.4, 1))
    modes <- LinearityApp:::plate_fill_modes(d, 'en')
    expect_equal(unname(modes), c('type', 'dilution', 'sample_dilution', 'OD', 'conc', 'column:group'))
    expect_equal(names(modes)[c(3, 6)], c('Sample + dilution', 'group'))
    expect_equal(unname(LinearityApp:::plate_fill_modes(d[, c('well', 'type', 'OD')])), c('type', 'OD'))
    fill <- function(mode) LinearityApp:::plate_fill(d, mode, 'en')
    lightness <- function(colour) colSums(grDevices::col2rgb(colour))

    # type: the wells keep the colours of their types, highlighted by type
    expect_null(fill('type')$colour)
    expect_equal(fill('type')$key, d$type)
    expect_null(fill('no such mode')$colour)
    # dilution: the less diluted, the darker; without a dilution, no colour
    x <- fill('dilution')
    expect_equal(is.na(x$colour), is.na(d$dilution))
    expect_lt(lightness(x$colour[4]), lightness(x$colour[5]))
    expect_equal(x$colour[4], x$colour[6])
    expect_match(as.character(shiny::tagList(x$legend)), 'No value (3)', fixed = TRUE)
    # sample + dilution: the hue is the sample, the lightness the dilution
    x <- fill('sample_dilution')
    expect_false(x$colour[4] == x$colour[6])
    expect_lt(lightness(x$colour[4]), lightness(x$colour[5]))
    expect_equal(x$key[4:6], c('a', 'a', 'b'))
    # OD: linear from 0, the blank almost white, the highest OD the darkest
    x <- fill('OD')
    expect_gt(lightness(x$colour[3]), 720)
    expect_equal(which.min(lightness(x$colour)), 1)
    expect_equal(x$text[c(1, 3)], c('2', '0.05'))
    # nominal concentration: the higher, the darker
    x <- fill('conc')
    expect_lt(lightness(x$colour[1]), lightness(x$colour[2]))
    expect_true(all(is.na(x$colour[3:6])))
    # user columns: categories
    x <- fill('column:group')
    expect_equal(x$colour[4], x$colour[5])
    expect_false(x$colour[4] == x$colour[6])
    expect_match(as.character(shiny::tagList(x$legend)), 'x (2)', fixed = TRUE)

    grids <- LinearityApp:::data_plate_grids(d, fill('sample_dilution'))
    expect_equal(grids$values['A', '5'], '10')
    expect_true(is.na(grids$colours['A', '1']))
    map <- as.character(LinearityApp:::plate_map(grids$codes, grids$values, grids$types, 'en',
                                                 colours = grids$colours, keys = grids$keys, legend = grids$legend))
    expect_match(map, 'data-key="a"', fixed = TRUE)
    expect_match(map, 'class="well-none"', fixed = TRUE)
    expect_match(map, 'Dilution:', fixed = TRUE)
    expect_false(grepl('well-standard', map, fixed = TRUE))
})

test_that('wells are ordered by column or by row', {
    expect_equal(LinearityApp:::well_order(c('B1', 'A2', 'A1', 'A10', 'A9')), c(3, 1, 2, 5, 4))
    expect_equal(LinearityApp:::well_order(c('B1', 'A2', 'A1', 'A10', 'A9'), 'row'), c(3, 2, 5, 4, 1))
})

test_that('results module shows quality controls', {
    curve <- fake_curve()
    qc_result <- shiny::isolate(curve$result())
    qc_result$qc <- data.frame(id = 'QC-L', nominal = 2, conc = 2.2, recovery = 110, OD = 0.3, flag = 'OK')
    curve$result <- shiny::reactive(qc_result)
    shiny::testServer(LinearityApp:::mod_results_server, args = list(lang = 'en', curve = fake_curve()), {
        # without quality controls: the samples alone, no sub-tabs
        expect_false(grepl('view_tabs', output$view$html, fixed = TRUE))
        expect_match(output$view$html, 'datatables', fixed = TRUE)
    })
    shiny::testServer(LinearityApp:::mod_results_server, args = list(lang = 'en', curve = curve), {
        # the samples and the quality controls on two sub-tabs
        expect_match(output$view$html, 'view_tabs', fixed = TRUE)
        expect_match(output$view$html, '>Samples<', fixed = TRUE)
        expect_match(output$view$html, 'Quality controls', fixed = TRUE)
        expect_match(output$qc_table, 'Nom', fixed = TRUE)
        path <- output$download
        expect_equal(readxl::excel_sheets(path), c('Results', 'Quality controls', 'Legend'))
        expect_equal(readxl::read_excel(path, sheet = 'Quality controls')$id, 'QC-L')
        # the recovery follows the measured concentration it is calculated from
        expect_equal(names(readxl::read_excel(path, sheet = 'Quality controls')),
                     c('id', 'Nom', 'OD', 'C', 'Rec', 'RS'))
    })
})

test_that('the rounding changes what the cells show, not the values', {
    curve <- fake_curve()
    r <- shiny::isolate(curve$result())
    r$qc <- data.frame(id = 'QC-M', nominal = 10, conc = 12.004, recovery = 120.04, OD = 0.30004, flag = 'OK')
    r$result$conc <- r$result$conc + 1e-4
    r$result$OD.corrected <- 4e-5
    exact <- r$result$conc
    curve$result <- shiny::reactive(r)
    rounding <- shiny::reactiveVal(list(fun = signif, par = 3))
    # the number format of each cell of a column of a sheet
    formats <- function(path, sheet, column) {
        wb <- openxlsx::loadWorkbook(path)
        names <- names(readxl::read_excel(path, sheet = sheet))
        styles <- Filter(function(s) s$sheet == sheet && match(column, names) %in% s$cols, wb$styleObjects)
        unique(vapply(styles, function(s) s$style$numFmt$formatCode, ''))
    }
    shiny::testServer(LinearityApp:::mod_results_server,
                      args = list(lang = 'en', curve = curve, rounding = rounding), {
        path <- output$download
        qc_cell <- readxl::read_excel(path, sheet = 'Quality controls')
        cells <- readxl::read_excel(path, sheet = 'Results')
        # the cells keep the values at full precision...
        expect_equal(qc_cell$C, 12.004)
        expect_equal(qc_cell$Rec, 120.04)
        expect_equal(qc_cell$OD, 0.30004)
        expect_equal(sort(cells$C), sort(exact))
        expect_equal(unique(cells$OD.net), 4e-5)
        expect_equal(sort(session$returned$table()$C), sort(exact))
        # ...and show them rounded: the OD to four significant digits, the concentrations as chosen
        expect_equal(formats(path, 'Quality controls', 'OD'), '0.0000')
        expect_equal(formats(path, 'Quality controls', 'C'), '0.0')
        expect_equal(formats(path, 'Quality controls', 'Rec'), '0.0')
        # a signal just above the background reads 4.000E-05, not 0.0000
        expect_equal(formats(path, 'Results', 'OD.net'), '0.000E+00')
        rounding(list(fun = round, par = 2))
        session$flushReact()
        path <- output$download
        expect_equal(readxl::read_excel(path, sheet = 'Quality controls')$C, 12.004)
        expect_equal(formats(path, 'Quality controls', 'C'), '0.00')
        # the table on the screen rounds the same way
        defs <- output$qc_table
        expect_match(defs, 'toFixed(n)', fixed = TRUE)
        # the result itself keeps full precision
        expect_equal(shiny::isolate(curve$result())$result$conc, exact)
    })
})

test_that('the formats show the significant digits, e-notation at the extremes', {
    excel_formats <- LinearityApp:::excel_formats
    expect_equal(excel_formats(c(0.10004, 4e-4, 1.2345, 0.99996, 0, 12345, 4e-5, 2e5, NA), 'signif', 4),
                 c('0.0000', '0.0000000', '0.000', '0.000', '0.000', '0', '0.000E+00', '0.000E+00', NA))
    expect_equal(excel_formats(c(1.5, NA, 120.04), 'round', c(2, 2, 0)), c('0.00', NA, '0'))
    expect_equal(excel_formats(123, 'round', -1), '0')
    expect_equal(LinearityApp:::signif_decimals(c(0.001, 1000, 0.1, 0), 3), c(5L, 0L, 3L, 2L))
    formats <- LinearityApp:::value_formats(data.frame(OD = 1, OD.corrected = 1, conc = 1, recovery = c(1, 2),
                                                       .digits = c(1, 2)), round, 2)
    expect_equal(formats$OD, list(fun = 'signif', digits = 4L))
    expect_equal(formats$conc, list(fun = 'round', digits = 2))
    expect_equal(formats$recovery$digits, c(1L, 2L))
})

test_that('results are ordered by well, columns are chosen and exported to Excel', {
    r <- calculate(check_assay(read_assay(sample_path('bca_plate.xlsx'))), 'LRM')
    curve <- fake_curve()
    curve$result <- shiny::reactive(r)
    by <- shiny::reactiveVal('column')
    shiny::testServer(LinearityApp:::mod_results_server, args = list(lang = 'en', curve = curve, by = by), {
        out <- session$returned$table()
        expect_equal(names(out)[1:3], c('well', 'id', 'sample'))
        expect_equal(tail(names(out), 7), c('C', 'C.est', 'C.low', 'C.up', 'RS', 'VS', 'Inc'))
        # the headers survive an import into R as they are
        expect_identical(names(out), make.names(names(out)))
        expect_equal(out$well[1:3], c('A3', 'B3', 'C3'))
        by('row')
        session$flushReact()
        expect_equal(session$returned$table()$well[1:3], c('A3', 'A4', 'A5'))

        session$setInputs(columns = c('well', 'C', 'RS'))
        expect_equal(names(session$returned$table()), c('well', 'C', 'RS'))
        saved <- readxl::read_excel(output$download, sheet = 'Results')
        expect_equal(names(saved), c('well', 'C', 'RS'))
        expect_equal(saved$well[1:3], c('A3', 'A4', 'A5'))
        # the legend is on a sheet of its own and explains only what is exported
        legend <- readxl::read_excel(output$download, sheet = 'Legend')
        expect_equal(legend$Abbreviation, c('C', 'RS'))
        expect_match(output$legend$html, 'abbr-legend', fixed = TRUE)
        expect_match(output$table, 'orderData', fixed = TRUE)
    })
})

test_that('out-of-range options reach the calculation', {
    opts <- shiny::reactiveVal(list(explore = TRUE, extrapolate = 'below', substitution = 'fixed', fixed_value = 0))
    shiny::testServer(LinearityApp:::mod_curve_server,
                      args = list(lang = 'en', data = shiny::reactive(load_sample('griess')),
                                  rounding = rounding_3(), options = opts), {
        session$setInputs(model = 'LRM', weights = 'none', xtitle = 'x', xunits = '', ytitle = 'y')
        res <- session$returned$result()$result
        expect_false(anyNA(res$conc.est[res$flag == '< LLOQ']))
        expect_true(all(res$conc.est[res$flag == 'OD <= blank'] == 0))
        expect_true(all(is.na(res$conc[res$flag != 'OK'])))
        # without the exploration mode the result has only the values within the range
        opts(list(explore = FALSE, extrapolate = 'below', substitution = 'fixed'))
        session$flushReact()
        res <- session$returned$result()$result
        expect_false('conc.est' %in% names(res))
        expect_true(all(is.na(res$conc.lower[is.na(res$conc)])))
        expect_true(all(res$value.source[is.na(res$conc)] == 'No estimate'))
    })
    shiny::testServer(LinearityApp:::mod_quant_options_server, {
        # off: no exploratory value, whatever the options below
        session$setInputs(explore = FALSE, below = TRUE, above = TRUE, nondetects = TRUE, nd_method = 'lod',
                          lod_source = 'blank', lod_divisor = 'lod_sqrt2', fixed_value = 0)
        out <- session$returned()
        expect_false(out$explore)
        expect_equal(out$extrapolate, character(0))
        expect_null(out$lod)
        expect_equal(out$substitution, 'none')
        session$setInputs(explore = TRUE, below = TRUE, above = FALSE)
        out <- session$returned()
        expect_equal(out$extrapolate, 'below')
        expect_equal(out$lod, 'blank')
        expect_equal(out$substitution, 'lod_sqrt2')
        # a known LOD must be a positive number
        session$setInputs(lod_source = 'manual', lod_value = NA)
        expect_null(session$returned()$lod)
        session$setInputs(lod_value = 0.05, lod_divisor = 'lod_half')
        expect_equal(session$returned()$lod, 0.05)
        expect_equal(session$returned()$substitution, 'lod_half')
        # a fixed value needs no LOD; it must be a number of 0 or more
        session$setInputs(nd_method = 'fixed', fixed_value = 0.2)
        expect_null(session$returned()$lod)
        expect_equal(session$returned()$substitution, 'fixed')
        expect_equal(session$returned()$fixed_value, 0.2)
        session$setInputs(fixed_value = -1)
        expect_equal(session$returned()$substitution, 'none')
        # the non-detects are left without a value unless asked for
        session$setInputs(nondetects = FALSE, fixed_value = 0)
        expect_equal(session$returned()$substitution, 'none')
    })
})

test_that('standard points are excluded and restored by clicking on the curve', {
    data <- shiny::reactive(check_assay(read_assay(sample_path('bca_plate.xlsx'))))
    clicked_point <- NULL
    local_mocked_bindings(nearPoints = function(df, ...) df[df$key == clicked_point, ], .package = 'shiny')
    tab_calls <- logical(0)
    local_mocked_bindings(toggle_refit_tab = function(session, show, lang) tab_calls <<- c(tab_calls, show))
    shiny::testServer(LinearityApp:::mod_curve_server,
                      args = list(lang = 'en', data = data, rounding = rounding_3()), {
        session$setInputs(model = 'QRM', weights = 'none',
                          xtitle = 'x', xunits = '', ytitle = 'y')
        n_used <- nrow(session$returned$result()$standard_data)

        clicked_point <<- 'B1'
        session$setInputs(curve_click = list(x = 1, y = 1))
        session$setInputs(reason = '   ', confirm_exclude = 1)
        expect_equal(nrow(session$returned$exclusions()), 0)

        session$setInputs(reason = 'bubble in the well', confirm_exclude = 2)
        expect_equal(session$returned$exclusions()$key, 'B1')
        expect_equal(nrow(session$returned$result()$standard_data), n_used - 1)
        expect_equal(session$returned$result()$exclusions$reason, 'bubble in the well')
        expect_match(output$exclusions_table, 'bubble in the well', fixed = TRUE)
        # the original and the refitted calibration are compared on a tab of their own
        expect_equal(tab_calls, TRUE)
        expect_match(output$exclusions$html, 'Original vs refitted', fixed = TRUE)
        expect_false(is.null(session$returned$result()$original_fit))
        expect_match(output$effect$html, 'Effect of the excluded points', fixed = TRUE)
        expect_match(output$effect_coefs, 'Refitted', fixed = TRUE)
        expect_match(output$effect_back_calc, 'Refitted calculated', fixed = TRUE)
        expect_match(output$effect_back_calc, '<td> Yes </td>', fixed = TRUE)
        expect_match(output$exclusions_table, '<td> S2 </td>', fixed = TRUE)
        expect_match(output$effect_summary, 'Mean absolute relative error', fixed = TRUE)
        expect_match(output$refit_note$html, 'refitted without 1 excluded', fixed = TRUE)
        expect_equal(nrow(session$returned$effect_tables()$back_calc), n_used)
        # the exclusion is listed in the table, not repeated as a warning
        expect_false(any(grepl('excluded from the fit', message_text(session$returned$result()$notes))))

        session$setInputs(curve_click = list(x = 2, y = 2))
        session$setInputs(confirm_restore = 1)
        expect_equal(nrow(session$returned$exclusions()), 0)
        expect_null(session$returned$effect_tables())
        expect_null(output$refit_note)
        expect_equal(tab_calls, c(TRUE, FALSE))

        # a standard reason is stored with its label
        clicked_point <<- 'C2'
        session$setInputs(curve_click = list(x = 3, y = 3))
        session$setInputs(reason_choice = 'pipetting', reason = '', confirm_exclude = 3)
        expect_equal(session$returned$exclusions()$reason, 'Pipetting error')
        session$setInputs(restore_all = 1)
        expect_equal(nrow(session$returned$exclusions()), 0)

        # "other" needs a text
        session$setInputs(curve_click = list(x = 3, y = 3))
        session$setInputs(reason_choice = 'other', reason = '', confirm_exclude = 4)
        expect_equal(nrow(session$returned$exclusions()), 0)
    })
})

test_that('standard points are excluded and restored by clicking on the residuals and on the bias', {
    data <- shiny::reactive(check_assay(read_assay(sample_path('bca_plate.xlsx'))))
    clicked_point <- NULL
    local_mocked_bindings(nearPoints = function(df, ...) df[df$key == clicked_point, ], .package = 'shiny')
    shiny::testServer(LinearityApp:::mod_curve_server,
                      args = list(lang = 'en', data = data, rounding = rounding_3()), {
        session$setInputs(model = 'QRM', weights = 'none', xtitle = 'x', xunits = '', ytitle = 'y')
        clicked_point <<- 'B1'
        session$setInputs(resid_click = list(x = 1, y = 1))
        session$setInputs(reason_choice = 'pipetting', reason = '', confirm_exclude = 1)
        expect_equal(session$returned$exclusions()$key, 'B1')
        # the excluded well is a red cross on the residuals: a click restores it
        session$setInputs(resid_click = list(x = 2, y = 2))
        session$setInputs(confirm_restore = 1)
        expect_equal(nrow(session$returned$exclusions()), 0)

        session$setInputs(bias_click = list(x = 1, y = 1))
        session$setInputs(reason_choice = 'outlier', reason = '', confirm_exclude = 2)
        expect_equal(session$returned$exclusions()$key, 'B1')
        session$setInputs(bias_click = list(x = 2, y = 2))
        session$setInputs(confirm_restore = 2)
        expect_equal(nrow(session$returned$exclusions()), 0)
    })
})

test_that('a click on a row of the comparison of models chooses its model', {
    data <- shiny::reactive(load_sample('griess'))
    chosen <- NULL
    local_mocked_bindings(updateRadioButtons = function(session, inputId, ..., selected = NULL) {
        if (inputId == 'model') chosen <<- selected
    }, .package = 'shiny')
    shiny::testServer(LinearityApp:::mod_curve_server,
                      args = list(lang = 'en', data = data, rounding = rounding_3()), {
        session$setInputs(model = 'LRM', weights = 'none', xtitle = 'x', xunits = '', ytitle = 'y')
        models <- comparison()$model
        session$setInputs(compare_click = list(row = 2, nonce = 1))
        expect_equal(chosen, models[2])
        # a row beyond the table changes nothing
        session$setInputs(compare_click = list(row = length(models) + 1, nonce = 2))
        expect_equal(chosen, models[2])
    })
    ui <- as.character(LinearityApp:::mod_curve_ui('curve', 'en'))
    expect_match(ui, 'class="click-table" data-input="curve-compare_click"', fixed = TRUE)
    expect_match(ui, 'curve-resid_click', fixed = TRUE)
    expect_match(ui, 'curve-bias_click', fixed = TRUE)
})

test_that('R2 is shown as an infographic and quantification moved to the result summary', {
    data <- shiny::reactive(load_sample('griess'))
    shiny::testServer(LinearityApp:::mod_curve_server,
                      args = list(lang = 'en', data = data, rounding = rounding_3()), {
        session$setInputs(model = 'LRM', weights = 'none', xtitle = 'x', xunits = '', ytitle = 'y')
        expect_error(output$quantification)
        # R2, mean error and lack of fit in one row
        expect_match(output$curve_stats$html,
                     'curve-stats.*R² = .*>0.9847</strong>.*Mean \\|error\\| = .*Lack-of-fit: ')
        # both warnings of this run are shown by the statistics: no warnings box
        expect_null(output$notes)
        expect_match(output$coefs, 'ci.lower', fixed = TRUE)
        # the row of the chosen model is shaded in the comparison of models
        row <- match('LRM', calibration_models())
        expect_match(output$compare_mark$html, sprintf('tr:nth-child(%d)', row), fixed = TRUE)
        session$setInputs(model = '4PL')
        expect_match(output$compare_mark$html, sprintf('tr:nth-child(%d)', match('4PL', calibration_models())),
                     fixed = TRUE)
    })
})

test_that('infographics count the sample wells and place R2 on its scale', {
    flags <- c('OD <= blank', 'OD <= blank', rep('< LLOQ', 8), rep('OK', 6), '> ULOQ', 'Missing OD')
    counts <- LinearityApp:::quantification_counts(flags)
    expect_equal(unname(counts), c(2, 8, 6, 1, 1))
    html <- as.character(LinearityApp:::quantification_ui(flags, 'en'))
    # red, orange and green segments in this order, sized by the counts
    expect_match(html, 'quant-od_le_nc.*flex-grow: 2;.*quant-below.*flex-grow: 8;.*quant-ok.*flex-grow: 6;')
    expect_match(html, '6 of 18 sample wells quantified', fixed = TRUE)
    expect_null(LinearityApp:::quantification_ui(character(0)))

    # R² is descriptive: no colour, no criterion
    r2 <- function(x) as.character(LinearityApp:::r2_ui(x))
    expect_match(r2(0.99421), 'R² = <strong>0.9942</strong>', fixed = TRUE)
    expect_false(grepl('zone-', r2(0.5), fixed = TRUE))
    expect_false(grepl('criterion (', r2(0.995), fixed = TRUE))
    expect_match(r2(0.5), 'descriptive, not an acceptance criterion', fixed = TRUE)
    expect_null(LinearityApp:::r2_ui(NA))

    lof <- function(p, reason = NA_character_) as.character(LinearityApp:::lof_ui(list(p = p, reason = reason), 'en'))
    expect_match(lof(0.47), 'Lack-of-fit: p = <strong class="zone-good">0.47</strong>', fixed = TRUE)
    expect_match(lof(0.08), 'zone-fair', fixed = TRUE)
    expect_match(lof(0.10), 'zone-fair', fixed = TRUE)
    expect_match(lof(0.05), 'zone-poor', fixed = TRUE)
    expect_match(lof(1e-6), '>&lt; 0.001</strong>', fixed = TRUE)
    # an unavailable test says why
    expect_match(lof(NA, 'no_replicates'), 'Lack-of-fit test unavailable: no replicates of the standards', fixed = TRUE)
    expect_match(lof(NA, 'too_few_levels'), 'Lack-of-fit test unavailable: too few levels for the model', fixed = TRUE)
    expect_match(lof(NA, 'zero_pure_error'), 'Lack-of-fit test unavailable: zero within-level variance', fixed = TRUE)
    expect_match(as.character(LinearityApp:::lof_ui(list(p = NA, reason = 'zero_pure_error'), 'ru')),
                 'Тест неадекватности недоступен: нулевая дисперсия внутри уровней', fixed = TRUE)
})

test_that('the mean error of the back-calculated standards matches the comparison of models', {
    d <- load_sample('griess')
    r <- calculate(d, model = 'LRM')
    expected <- compare_models(r$standard_data)
    expected <- expected$mean.abs.error[expected$model == 'LRM']
    # descriptive: not compared with the allowed bias of a level
    html <- as.character(LinearityApp:::mean_error_ui(r$fit, 'en'))
    expect_match(html, sprintf('Mean |error| = <strong>%.1f%%</strong>', expected), fixed = TRUE)
    expect_false(grepl('zone-', html, fixed = TRUE))
    expect_null(LinearityApp:::mean_error_ui(NULL))
})

test_that('the flags of the sample wells are counted above the result table', {
    flags <- c('OD <= blank', rep('< LLOQ', 3), rep('OK', 5), '> ULOQ', 'Missing OD')
    html <- as.character(LinearityApp:::flags_ui(flags, 'en'))
    expect_match(html, 'Flags of the sample wells: 11 wells', fixed = TRUE)
    # one segment per flag, in the order of the concentration
    expect_match(html, 'quant-segment flag-od_le_nc.*flex-grow: 1;.*flag-below.*flex-grow: 3;.*flag-ok.*flex-grow: 5;.*flag-above.*flag-missing')
    expect_match(html, '>\\s*5\\s*<span class="stat-share">45%</span>')
    # the short flags of the table are spelled out on the tiles
    expect_match(html, 'Below the lowest calibrator', fixed = TRUE)
    expect_match(html, 'Above the highest calibrator', fixed = TRUE)
    # the rare flags get a tile only when they occur
    expect_match(html, 'flag-missing', fixed = TRUE)
    expect_false(grepl('flag-no_solution', html, fixed = TRUE))
    expect_null(LinearityApp:::flags_ui(character(0)))

    # the same counts whatever the options for out-of-range samples
    data <- load_sample('griess')
    counts <- function(...) {
        curve <- fake_curve()
        curve$result <- shiny::reactive(calculate(data, 'LRM', ...))
        html <- NULL
        shiny::testServer(LinearityApp:::mod_results_server, args = list(lang = 'en', curve = curve),
                          html <<- output$flags$html)
        html
    }
    plain <- counts()
    expect_match(plain, 'flag-tile', fixed = TRUE)
    expect_identical(counts(extrapolate = c('below', 'above'), substitution = 'fixed'), plain)
})

test_that('the comparison tab is inserted after the model parameters and removed', {
    calls <- list()
    local_mocked_bindings(
        nav_insert = function(id, nav, target, position, select, session) {
            calls[[length(calls) + 1]] <<- list('insert', id, target, position, select, as.character(nav))
        },
        nav_remove = function(id, target, session) calls[[length(calls) + 1]] <<- list('remove', id, target),
        .package = 'bslib')
    session <- list(ns = shiny::NS('curve'))
    LinearityApp:::toggle_refit_tab(session, TRUE, 'ru')
    LinearityApp:::toggle_refit_tab(session, FALSE, 'ru')
    expect_equal(calls[[1]][2:5], list('tabs', 'coefs', 'after', FALSE))
    expect_match(calls[[1]][[6]], tr('effect.tab', 'ru'), fixed = TRUE)
    expect_match(calls[[1]][[6]], 'curve-effect', fixed = TRUE)
    expect_equal(calls[[2]], list('remove', 'tabs', 'refit'))
    expect_match(as.character(LinearityApp:::mod_curve_ui('curve', 'en')), 'id="curve-tabs"', fixed = TRUE)
})

test_that('the background has its own sub-tab, first, while the curve opens', {
    html <- as.character(LinearityApp:::mod_curve_ui('curve', 'en'))
    values <- regmatches(html, gregexpr('data-value="[a-z]+"', html))[[1]]
    expect_equal(values[1:3], c('data-value="background"', 'data-value="curve"', 'data-value="coefs"'))
    expect_match(html, '<div class="tab-pane active[^>]*data-value="curve"')
    expect_false(grepl('<div class="tab-pane active[^>]*data-value="background"', html))
    # the roles are chosen inside the Background sub-tab, not in the sidebar
    pane <- regmatches(html, regexpr('<div class="tab-pane[^>]*data-value="background".*?<div class="tab-pane[^>]*data-value="curve"',
                                     html))
    expect_match(pane, 'id="curve-background"', fixed = TRUE)
    sidebar <- regmatches(html, regexpr('<aside.*</aside>', html))
    expect_false(grepl('id="curve-background"', sidebar, fixed = TRUE))

    # blanks 0.04 and 0.16, a negative control 0.40; three standard levels only: the curve cannot be fitted
    conc <- c(1, 2, 4)
    data <- data.frame(sample.name = c(rep(NA, 9), 'A'), sample.date = NA,
                       type = c(rep('standard', 6), 'blank', 'blank', 'NC', 'sample'),
                       conc = c(conc, conc, NA, NA, NA, NA), dilution = c(rep(NA, 9), 1),
                       OD = c(0.02 * conc + 0.10, 0.02 * conc + 0.10, 0.04, 0.16, 0.40, 0.30))
    data <- check_assay(normalize_table(data))
    shiny::testServer(LinearityApp:::mod_curve_server,
                      args = list(lang = 'en', data = shiny::reactive(data), rounding = rounding_3()), {
        session$setInputs(model = 'QRM', weights = 'none', xtitle = 'x', xunits = '', ytitle = 'y')
        expect_error(session$returned$result())
        expect_match(output$background_table, '0.1000', fixed = TRUE)
        wells <- output$background_wells
        expect_match(wells, '>\\s*Deviation\\s*<')
        expect_match(wells, '+0.3000', fixed = TRUE)
        expect_match(output$background_plot$src, '^data:image/png')
        expect_match(output$background_notes$html, 'Not used: Negative control', fixed = TRUE)
        session$setInputs(background = c('blank', 'NC'))
        expect_match(output$background_table, '0.2000', fixed = TRUE)
        # hiding calibrators changes the plot only
        session$setInputs(bg_levels = c('1', '2'))
        expect_match(output$background_plot$src, '^data:image/png')
        session$setInputs(bg_levels = character(0))
        expect_match(output$background_plot$src, '^data:image/png')
        expect_match(output$background_table, '0.2000', fixed = TRUE)
    })
})

test_that('a double click on a row excludes or restores a well, the rows keep their order', {
    plate <- load_sample('bca')
    # a negative control: its role is not ticked, its well can still be excluded
    nc <- plate[plate$type == 'blank', ][1, ]
    nc$type <- 'NC'
    nc$OD <- 0.3
    plate <- rbind(plate, nc)
    keys <- well_keys(plate)
    blanks <- keys[plate$type == 'blank']
    shiny::testServer(LinearityApp:::mod_curve_server,
                      args = list(lang = 'en', data = shiny::reactive(plate), rounding = rounding_3()), {
        session$setInputs(model = 'LRM', weights = 'none', xtitle = 'x', xunits = '', ytitle = 'y')
        rows <- function() LinearityApp:::background_wells_table(background_info(), 'en')$Position
        before <- rows()
        expect_equal(before, c(blanks, keys[plate$type == 'NC']))
        # the first blank: excluded with a reason, it keeps its row
        session$setInputs(background_dblclick = list(key = blanks[1], nonce = 1))
        session$setInputs(reason_choice = 'outlier', reason = '', confirm_exclude = 1)
        expect_equal(session$returned$background_exclusions()$key, blanks[1])
        expect_equal(rows(), before)
        expect_match(output$background_wells, 'excluded: Outlier', fixed = TRUE)
        # a second double click restores it
        session$setInputs(background_dblclick = list(key = blanks[1], nonce = 2))
        session$setInputs(confirm_restore = 1)
        expect_equal(nrow(session$returned$background_exclusions()), 0)
        # the negative control is not subtracted: excluded all the same, the background does not change and
        # the report does not list it
        nc_key <- keys[plate$type == 'NC']
        value <- background_info()$value
        session$setInputs(background_dblclick = list(key = nc_key, nonce = 3))
        session$setInputs(reason_choice = 'outlier', reason = '', confirm_exclude = 2)
        expect_equal(session$returned$background_exclusions()$key, nc_key)
        expect_equal(background_info()$value, value)
        expect_match(output$background_wells, 'excluded: Outlier', fixed = TRUE)
        expect_false(grepl('excluded by the user', LinearityApp:::background_text(background_info(), 'en')))
        # ticked, its role keeps the exclusion: it is listed
        session$setInputs(background = c('blank', 'NC'))
        expect_equal(background_info()$n, length(blanks))
        expect_match(LinearityApp:::background_text(background_info(), 'en'), nc_key, fixed = TRUE)
        session$setInputs(background = 'blank')
        session$setInputs(background_dblclick = list(key = nc_key, nonce = 6))
        session$setInputs(confirm_restore = 3)
        expect_equal(nrow(session$returned$background_exclusions()), 0)

        # a standard point: excluded and restored from its row, which stays in place
        points <- function() LinearityApp:::standard_points_table(session$returned$result(), 'en')
        order_before <- points()$Position
        point <- order_before[3]
        session$setInputs(points_dblclick = list(key = point, nonce = 4))
        session$setInputs(reason_choice = 'pipetting', reason = '', confirm_exclude = 3)
        expect_equal(session$returned$exclusions()$key, point)
        tab <- points()
        expect_equal(tab$Position, order_before)
        # no column of reasons: the empty back-calculated value tells, the row is grey in the app
        expect_false('Not back-calculated' %in% names(tab))
        expect_equal(tab[['Back-calculated']][3], '')
        marked <- LinearityApp:::standard_points_table(session$returned$result(), 'en', highlight = TRUE)
        expect_equal(marked$Position[3], paste0('<span class="pt-excluded">', point, '</span>'))
        expect_false(grepl('pt-excluded', marked$Position[2], fixed = TRUE))
        session$setInputs(points_dblclick = list(key = point, nonce = 5))
        session$setInputs(confirm_restore = 2)
        expect_equal(nrow(session$returned$exclusions()), 0)
        expect_equal(points()$Position, order_before)
    })
    html <- as.character(LinearityApp:::mod_curve_ui('curve', 'en'))
    expect_match(html, 'class="dblclick-table" data-input="curve-background_dblclick"', fixed = TRUE)
    expect_match(html, 'class="dblclick-table" data-input="curve-points_dblclick"', fixed = TRUE)
    # the button restoring the background wells under all the tables
    expect_match(html, 'id="curve-background_wells".*id="curve-background_restore"')
})

test_that('calibrators can be hidden from the plot of the background wells', {
    html <- as.character(LinearityApp:::mod_curve_ui('curve', 'en'))
    expect_match(html, '<div class="level-toggles">', fixed = TRUE)
    expect_match(html, 'id="curve-bg_levels"', fixed = TRUE)
    expect_match(html, 'Calibrators on the plot', fixed = TRUE)

    data <- load_sample('bca')
    bg <- calculate(data, 'LRM')$background
    std <- data[data$type == 'standard', c('conc', 'OD')]
    all <- LinearityApp:::background_points(bg, std, 'en')
    expect_equal(attr(all, 'labels'), c('Wash-buffer\nblank', paste0('S', 7:1, '\n', c(0.031, 0.063, 0.125, 0.25, 0.5, 1, 2))))
    # the strong levels hidden: the names stay those of all levels, the axis follows the points left
    low <- LinearityApp:::background_points(bg, std, 'en', shown = c('0.031', '0.063'))
    expect_equal(attr(low, 'labels'), c('Wash-buffer\nblank', 'S7\n0.031', 'S6\n0.063'))
    expect_equal(sum(low$kind == 'standard'), 4)
    expect_lt(max(low$OD), max(all$OD))
    p <- LinearityApp:::plot_background(bg, std, 'en', shown = character(0))
    expect_equal(sort(unique(p$data$kind)), 'used')
    expect_lt(diff(ggplot2::layer_scales(p)$y$range$range), 0.01)

    # the table of the standard levels and the plot of the bias share a block; the legend is a tooltip
    expect_match(html, '<div class="std-block">', fixed = TRUE)
    block <- regmatches(html, regexpr('<div class="std-block">.*?id="curve-bias"', html))
    expect_match(block, 'id="curve-standards"', fixed = TRUE)
    expect_false(grepl('<p class="text-muted small">When a level', html, fixed = TRUE))
    expect_match(html, '<template>When a level has fewer back-calculated wells', fixed = TRUE)
})

test_that('background wells are excluded and restored by clicking on the plot', {
    data <- load_sample('bca')
    data$OD[data$type == 'blank'] <- c(0.075, 0.175)
    high <- well_keys(data)[data$type == 'blank'][2]
    clicked_point <- NULL
    local_mocked_bindings(nearPoints = function(df, ...) df[df$key %in% clicked_point, ], .package = 'shiny')
    shiny::testServer(LinearityApp:::mod_curve_server,
                      args = list(lang = 'en', data = shiny::reactive(data), rounding = rounding_3()), {
        session$setInputs(model = 'LRM', weights = 'none', xtitle = 'x', xunits = '', ytitle = 'y')
        expect_equal(session$returned$result()$nc_value, 0.125)
        expect_match(output$background_warning$html, 'Mean signal of the lowest calibrator S7 (0.031) is at or below',
                     fixed = TRUE)
        clicked_point <<- high
        session$setInputs(background_click = list(x = 1, y = 0.175))
        session$setInputs(reason_choice = 'outlier', reason = '', confirm_exclude = 1)
        expect_equal(session$returned$background_exclusions()$key, high)
        expect_equal(session$returned$result()$nc_value, 0.075)
        expect_null(output$background_warning)
        # the standard exclusions are not touched
        expect_equal(nrow(session$returned$exclusions()), 0)
        expect_match(output$background_table, '1/2', fixed = TRUE)
        expect_match(output$background_restore$html, 'Restore all background wells', fixed = TRUE)
        # a click on the cross restores the well
        session$setInputs(background_click = list(x = 1, y = 0.175))
        session$setInputs(confirm_restore = 1)
        expect_equal(nrow(session$returned$background_exclusions()), 0)
        expect_equal(session$returned$result()$nc_value, 0.125)
    })
})

test_that('no background subtraction is an explicit choice; an unavailable background locks the exports', {
    shiny::testServer(LinearityApp:::mod_curve_server,
                      args = list(lang = 'en', data = shiny::reactive(load_sample('bca')), rounding = rounding_3()), {
        session$setInputs(model = 'LRM', weights = 'none', xtitle = 'x', xunits = ', ng/ml', ytitle = 'y')
        expect_equal(session$returned$result()$background$status, 'ok')
        expect_null(session$returned$export_lock())
        expect_null(output$background_alert)
        # all roles unticked while subtraction is chosen: nothing is subtracted silently
        session$setInputs(background = character(0))
        expect_equal(session$returned$result()$background$status, 'unavailable')
        expect_match(output$background_alert$html, 'Background unavailable', fixed = TRUE)
        expect_match(output$background_warning$html, 'Background unavailable', fixed = TRUE)
        expect_match(output$verdict$html, 'Background unavailable', fixed = TRUE)
        # the reason is in the box above the plots, not repeated in the warnings
        expect_null(output$notes)
        expect_equal(session$returned$export_lock(), 'background')
        expect_match(output$save_plot_ui$html, 'export-locked', fixed = TRUE)
        # the raw wells stay visible
        expect_match(output$background_plot$src, '^data:image/png')
        # the explicit choice of no subtraction calculates without a correction
        session$setInputs(bg_mode = 'none')
        expect_equal(session$returned$result()$background$status, 'none')
        expect_null(session$returned$export_lock())
        expect_null(output$background_alert)
        # back to subtraction with the wash-buffer blank
        session$setInputs(bg_mode = 'subtract', background = 'blank')
        expect_equal(session$returned$result()$background$status, 'ok')
    })
    bare <- load_sample('bca')
    bare <- bare[bare$type != 'blank', ]
    shiny::testServer(LinearityApp:::mod_curve_server,
                      args = list(lang = 'en', data = shiny::reactive(bare), rounding = rounding_3()), {
        session$setInputs(model = 'LRM', weights = 'none', xtitle = 'x', xunits = ', ng/ml', ytitle = 'y')
        # a plate without background wells: no subtraction is chosen by default
        expect_equal(session$returned$result()$background$status, 'none')
        expect_null(session$returned$export_lock())
    })
    locked <- fake_curve()
    locked$export_lock <- shiny::reactive('background')
    shiny::testServer(LinearityApp:::mod_results_server, args = list(lang = 'en', curve = locked), {
        expect_match(output$download_ui$html, 'export-locked', fixed = TRUE)
    })
})

test_that('the interactive table rounds what it shows, not the values', {
    table <- data.frame(well = c('A1', 'A2'), conc = c(0.0000541, 2.5), conc.lower = c(1e-6, 2), OD = c(0.06, 0.2),
                        Rec = c(101, 120.04), flag = 'OK')
    formats <- list(conc = list(fun = 'signif', digits = 3), conc.lower = list(fun = 'signif', digits = 3),
                    OD = list(fun = 'signif', digits = 4L), Rec = list(fun = 'round', digits = c(1L, 2L)))
    widget <- LinearityApp:::results_datatable(table, 'en', formats = formats)
    expect_equal(widget$x$data$conc, table$conc)
    defs <- widget$x$options$columnDefs
    render <- Filter(function(d) !is.null(d$render), defs)
    # conc, conc.lower, OD and Rec (0-based)
    expect_equal(vapply(render, function(d) d$targets, 0), c(1, 2, 3, 4))
    expect_match(render[[1]]$render, 'toExponential(n - 1)', fixed = TRUE)
    expect_match(render[[3]]$render, 'n = 4;', fixed = TRUE)
    # the decimals of the recovery differ between the rows: read from a hidden column
    expect_match(render[[4]]$render, 'Number(row[7])', fixed = TRUE)
    expect_equal(widget$x$data$.digits.Rec, c(1L, 2L))
    hidden <- Filter(function(d) isFALSE(d$visible), defs)
    expect_equal(unlist(hidden[[1]]$targets), c(6, 7))
    # no formats: nothing to render
    defs <- LinearityApp:::results_datatable(data.frame(well = 'A1', OD = 0.1), 'en')$x$options$columnDefs
    expect_length(Filter(function(d) !is.null(d$render), defs), 0)
})

test_that('nothing is exported until the units of the calibrator are chosen', {
    data <- shiny::reactive(load_sample('griess'))
    shiny::testServer(LinearityApp:::mod_curve_server,
                      args = list(lang = 'en', data = data, rounding = rounding_3()), {
        session$setInputs(model = 'LRM', xtitle = 'x', xunits = '', ytitle = 'y')
        expect_false(session$returned$units_ok())
        # the button looks the same but asks for the units instead of downloading
        expect_match(output$save_plot_ui$html, 'id="proxy1-save_plot_locked"', fixed = TRUE)
        expect_false(grepl('shiny-download-link', output$save_plot_ui$html, fixed = TRUE))
        session$setInputs(xunits = ', ng/ml')
        expect_true(session$returned$units_ok())
    })
    locked <- fake_curve(units_ok = FALSE)
    shiny::testServer(LinearityApp:::mod_results_server, args = list(lang = 'ru', curve = locked), {
        expect_match(output$download_ui$html, 'export-locked', fixed = TRUE)
        # no message next to the button: it comes with a click
        expect_false(grepl(tr('export.units_needed', 'ru'), output$download_ui$html, fixed = TRUE))
    })
    shiny::testServer(LinearityApp:::mod_summary_server,
                      args = list(lang = 'en', curve = locked, rounding = rounding_3()), {
        expect_match(output$download_ui$html, 'export-locked', fixed = TRUE)
    })
    summary <- list(table = shiny::reactive(NULL), assessment = shiny::reactive(NULL),
                    warnings = shiny::reactive(character(0)))
    shiny::testServer(LinearityApp:::mod_report_server,
                      args = list(lang = 'en', curve = locked, summary = summary), {
        expect_match(output$download_ui$html, 'export-locked', fixed = TRUE)
    })
    modal <- as.character(units_modal('ru'))
    expect_match(modal, tr('export.units_title', 'ru'), fixed = TRUE)
    expect_match(modal, tr('export.units_needed', 'ru'), fixed = TRUE)
    expect_false(units_chosen(''))
    expect_false(units_chosen(NULL))
    expect_true(units_chosen(', nM'))
})

test_that('the design of the experiment says which analyses of the samples are shown', {
    d <- function(...) LinearityApp:::sample_design(...)
    none <- list(replicates = FALSE, dilutions = FALSE, qc = FALSE)
    expect_equal(d(NULL), none)
    # one well per sample at one dilution
    single <- data.frame(sample.name = c('A', 'B'), sample.date = NA, dilution = 1, conc = c(1, 2), OD = 1)
    expect_equal(d(single), none)
    # a set in two wells: replicates, also without values
    pair <- rbind(single, single[1, ])
    pair$conc <- NA
    expect_true(d(pair)$replicates)
    expect_false(d(pair)$dilutions)
    # a sample at two dilutions, one well each
    titrated <- single
    titrated$sample.name <- 'A'
    titrated$dilution <- c(1, 2)
    expect_equal(d(titrated)[c('replicates', 'dilutions')], list(replicates = FALSE, dilutions = TRUE))
    expect_true(d(single, data.frame(id = 'QC-L', conc = 1))$qc)
    expect_false(d(single, data.frame(id = character(0)))$qc)
})

test_that('a design without replicates or dilutions is said so in place of the sub-tabs', {
    curve <- fake_curve()
    data <- synthetic_data(function(x) 0.02 * x, sample_od = c(0.1, 0.2, 0.3))
    r <- calculate(data, 'LRM', criteria = accept_any())
    curve$result <- shiny::reactive(r)
    shiny::testServer(LinearityApp:::mod_summary_server,
                      args = list(lang = 'en', curve = curve, rounding = rounding_3()), {
        html <- output$final$html
        expect_match(html, html_escape(tr('summary.design_none', 'en')), fixed = TRUE)
        expect_false(grepl('final_view', html, fixed = TRUE))
        expect_false(grepl('final_replicates', html, fixed = TRUE))
        expect_false(analysable())
        # the exploratory values have no tab either
        expect_false(grepl('estimates_view', output$estimates$html, fixed = TRUE))
    })
})

test_that('quality controls without a value are listed with the reason', {
    curve <- fake_curve()
    r <- shiny::isolate(curve$result())
    r$qc <- data.frame(id = c('QC-L', 'QC-L', 'QC-H'), nominal = c(2, 2, 20), conc = c(NA, NA, 21), OD = 0.05,
                       flag = c('OD <= blank', 'OD <= blank', 'OK'))
    r$quality$qc <- LinearityApp:::assess_qc(r$qc, r$calibration_range, r$quality$criteria)
    curve$result <- shiny::reactive(r)
    shiny::testServer(LinearityApp:::mod_summary_server,
                      args = list(lang = 'en', curve = curve, rounding = rounding_3()), {
        # planned on the plate: the tab is there, the level without a value says why
        expect_true(design()$qc)
        accepted <- qc_table()$Accepted
        expect_equal(accepted[qc_table()$ID == 'QC-L'], paste(tr('quality.fail', 'en'), 'No result (OD <= blank)'))
        expect_equal(accepted[qc_table()$ID == 'QC-H'], tr('quality.pass', 'en'))
    })
})

test_that('the exploratory values have their tab once the exploration mode is on', {
    curve <- fake_curve()
    r <- calculate(load_sample('bca'), 'QRM')
    curve$result <- shiny::reactive(r)
    shiny::testServer(LinearityApp:::mod_summary_server,
                      args = list(lang = 'en', curve = curve, rounding = rounding_3()), {
        # switched on, without a value beyond the result: the tab says so instead of repeating the tables
        expect_true(exploring())
        expect_null(estimates())
        expect_match(output$estimates$html, html_escape(tr('summary.estimates_none', 'en')), fixed = TRUE)
        expect_false(grepl('estimates_view', output$estimates$html, fixed = TRUE))
    })
    off <- calculate(load_sample('bca'), 'QRM', explore = FALSE)
    curve$result <- shiny::reactive(off)
    shiny::testServer(LinearityApp:::mod_summary_server,
                      args = list(lang = 'en', curve = curve, rounding = rounding_3()), {
        expect_false(exploring())
    })
})

test_that('the template places the blanks and the no-capture controls and explains every type', {
    shiny::testServer(LinearityApp:::mod_template_server, args = list(lang = 'en'), {
        session$setInputs(size = '96', by = 'column', position = 'before', series_blank = 'B',
                          start = 100, step = 2, levels = 7, replicates = 2, samples = 4, qc_levels = 0)
        expect_equal(session$returned$layout()[['H', 1]], 'B')
        session$setInputs(edit = list(action = 'zero', wells = list('A5'), nonce = 1))
        session$setInputs(edit = list(action = 'ncc_sample', wells = list('B5'), level = '3', nonce = 2))
        session$setInputs(edit = list(action = 'ncc_standard', wells = list('C5'), level = '7', nonce = 3))
        grid <- session$returned$layout()
        expect_equal(unname(grid[1:3, 5]), c('Z', 'NCC-X3', 'NCC-S7'))
        # a sample or a level that is not on the plate is refused
        session$setInputs(edit = list(action = 'ncc_sample', wells = list('D5'), level = '9', nonce = 4))
        session$setInputs(edit = list(action = 'ncc_standard', wells = list('D5'), level = '8', nonce = 5))
        expect_true(is.na(session$returned$layout()[['D', 5]]))
        # the samples and the levels to choose from, next to their buttons
        expect_match(output$ncc_sample_tool$html, 'data-level-for="ncc_sample"', fixed = TRUE)
        expect_match(output$ncc_sample_tool$html, '<option value="4">X4</option>', fixed = TRUE)
        expect_match(output$ncc_standard_tool$html, '<option value="7">S7</option>', fixed = TRUE)

        # the zero calibrator after each series instead of the blank: the edits are discarded
        session$setInputs(series_blank = 'Z')
        grid <- session$returned$layout()
        expect_equal(unname(grid['H', 1:2]), c('Z', 'Z'))
        expect_true(is.na(grid[['B', 5]]))
    })
    ui <- as.character(LinearityApp:::mod_template_ui('template', 'ru'))
    for (key in c('template.group_samples', 'template.group_blanks', 'template.group_controls',
                  'template.series_blank', 'wells.title', 'wells.ncc_sample_about', 'wells.blank_sample_use')) {
        expect_match(ui, tr(key, 'ru'), fixed = TRUE, info = key)
    }
    for (key in c('template.sample_reps', 'template.sample_dir', 'template.sample_dir_h', 'template.sample_dir_v')) {
        expect_match(ui, tr(key, 'ru'), fixed = TRUE, info = key)
    }
    # the rows of the toolbar: standards and samples, blanks, no-capture controls, then clearing
    rows <- vapply(c('template.group_samples', 'template.group_blanks', 'template.group_controls',
                     'data-action="empty"'),
                   function(key) regexpr(if (grepl('=', key)) key else tr(key, 'ru'), ui, fixed = TRUE), 0)
    expect_false(is.unsorted(rows))
    for (action in c('blank', 'chromogen_blank', 'blank_sample', 'zero', 'ncc_wash', 'empty')) {
        expect_match(ui, sprintf('data-action="%s"', action), fixed = TRUE, info = action)
    }
    # the legend of an imported plate names the new types
    map <- as.character(LinearityApp:::plate_map(matrix(c('BS', 'CB', 'NCC-W', 'S1'), 2,
                                                        dimnames = list(c('A', 'B'), c('1', '2'))), lang = 'en'))
    expect_match(map, 'Blank sample (1)', fixed = TRUE)
    expect_match(map, 'No capture + buffer (1)', fixed = TRUE)
})

test_that('template samples have replicates and the calibrator is placed by level', {
    shiny::testServer(LinearityApp:::mod_template_server, args = list(lang = 'en'), {
        session$setInputs(size = '96', by = 'column', position = 'before', series_blank = 'B',
                          start = 100, step = 2, levels = 7, replicates = 2, samples = 10,
                          sample_reps = 2, sample_dir = 'horizontal', qc_levels = 0)
        grid <- session$returned$layout()
        expect_equal(unname(grid['A', 3:4]), c('X1', 'X1'))
        expect_equal(LinearityApp:::count_samples(grid), 10)
        # the Sample button makes pairs; the number of samples on the left follows
        session$setInputs(edit = list(action = 'sample', wells = list('A8', 'A9', 'A10', 'A11'), nonce = 1))
        expect_equal(unname(session$returned$layout()['A', 8:11]), c('X11', 'X11', 'X12', 'X12'))
        session$setInputs(samples = 12)
        # the replicates chosen next to the button; up to the edge of the plate
        expect_match(output$sample_tool$html, '<option value="2" selected>×2</option>', fixed = TRUE)
        session$setInputs(sample_level = '3')
        session$setInputs(edit = list(action = 'sample', wells = list('C11'), level = '3', nonce = 5))
        expect_equal(unname(session$returned$layout()['C', 11:12]), c('X13', 'X13'))
        session$setInputs(edit = list(action = 'empty', wells = list('C11', 'C12'), nonce = 6))
        session$setInputs(samples = 12)
        # more samples are added in pairs
        session$setInputs(samples = 13)
        grid <- session$returned$layout()
        expect_equal(sum(grid == 'X13', na.rm = TRUE), 2)
        # a calibrator of a level, or the whole series
        session$setInputs(edit = list(action = 'standard', wells = list('H12'), level = '3', nonce = 2))
        expect_equal(session$returned$layout()[['H', 12]], 'S3')
        session$setInputs(edit = list(action = 'standard', wells = list('F12', 'G12'), level = '0', nonce = 3))
        expect_equal(unname(session$returned$layout()[c('F', 'G'), 12]), c('S1', 'S2'))
        session$setInputs(edit = list(action = 'standard', wells = list('E12'), level = '8', nonce = 4))
        expect_true(is.na(session$returned$layout()[['E', 12]]))
        expect_match(output$standard_tool$html, 'data-level-for="standard"', fixed = TRUE)
        expect_match(output$standard_tool$html, '<option value="0">S1…S7 in order</option>', fixed = TRUE)
        # vertical replicates are a new structure: the edits are discarded
        session$setInputs(sample_dir = 'vertical')
        grid <- session$returned$layout()
        expect_equal(unname(grid[1:2, 3]), c('X1', 'X1'))
        expect_true(is.na(grid[['H', 12]]))
    })
})

test_that('the background roles of the plate are compared before the choice', {
    html <- as.character(LinearityApp:::mod_curve_ui('curve', 'en'))
    # between the title of the section and the choice of the wells subtracted
    expect_match(html, 'Background correction.*id="curve-bg_mode".*id="curve-background_compare_plot".*id="curve-background"')
    expect_match(html, "data-display-if=\"output.bg_compare_shown == &#39;TRUE&#39;\"", fixed = TRUE)

    plate <- data.frame(type = c(rep('blank', 3), rep('zero', 3), 'NC', 'chromogen_blank', 'chromogen_blank',
                                 'standard', 'standard'),
                        OD = c(0.050, 0.052, 0.051, 0.090, 0.093, 0.091, 0.06, 0.051, 0.053, 0.2, 0.4),
                        conc = c(rep(NA, 9), 1, 2), .key = paste0('A', 1:11))
    bg <- LinearityApp:::background_summary(plate, 'blank')
    cmp <- LinearityApp:::background_comparison(bg)
    # all the roles of the plate, ticked or not; NC has a single well and is left out of the test
    expect_equal(cmp$roles, c('blank', 'chromogen_blank', 'zero', 'NC'))
    expect_equal(cmp$untested, 'NC')
    expect_equal(cmp$status, 'ok')
    expect_equal(nrow(cmp$pairs), 3)
    ref <- stats::TukeyHSD(stats::aov(OD ~ factor(type, c('blank', 'chromogen_blank', 'zero')),
                                      data = plate[!plate$type %in% c('NC', 'standard'), ]))[[1]]
    expect_equal(sort(cmp$pairs$p), sort(unname(ref[, 'p adj'])))
    zero <- cmp$pairs[cmp$pairs$role2 == 'zero', ]
    expect_true(all(zero$p < 0.001) && all(zero$stars == '***'))
    expect_equal(cmp$pairs$stars[cmp$pairs$role1 == 'blank' & cmp$pairs$role2 == 'chromogen_blank'], '')
    expect_equal(LinearityApp:::background_comparison_notes(cmp, 'en'),
                 'Not compared, fewer than two wells with an OD: Negative control.')
    p <- LinearityApp:::plot_background_comparison(cmp, 'en')
    expect_s3_class(p, 'ggplot')
    # one colour for all the wells compared: no legend
    expect_equal(p$theme$legend.position, 'none')
    # only the significant pairs get a bracket
    signif <- ggplot2::layer_data(p, length(p$layers))
    expect_s3_class(p$layers[[length(p$layers)]]$geom, 'GeomSignif')
    expect_equal(sort(unique(signif$annotation)), '***')
    expect_equal(length(unique(signif$group)), 2)

    # an excluded well is left out of the test, still shown
    ex <- LinearityApp:::background_summary(plate, 'blank', exclude = data.frame(key = 'A1', reason = 'Outlier'))
    cmp_ex <- LinearityApp:::background_comparison(ex)
    expect_equal(cmp_ex$summary$n[cmp_ex$summary$role == 'blank'], 2)
    expect_true(cmp_ex$points$excluded[cmp_ex$points$key == 'A1'])
    # the points keep their positions when a well is excluded: a click finds the same well
    pos <- LinearityApp:::comparison_points(cmp)
    pos_ex <- LinearityApp:::comparison_points(cmp_ex)
    expect_equal(pos_ex$x, pos$x)
    expect_equal(pos_ex$kind[pos_ex$key == 'A1'], 'excluded')
    expect_equal(unique(pos$kind[pos$role == 'NC']), 'untested')
    expect_true(all(abs(pos$x - match(pos$role, cmp$roles)) < 0.2))
    # the plot is clickable
    expect_match(html, 'data-click-id="curve-background_compare_click" id="curve-background_compare_plot"', fixed = TRUE)

    # no significant difference: said under the plot, no bracket
    same <- LinearityApp:::background_comparison(LinearityApp:::background_summary(plate[c(1:3, 8:11), ], 'blank'))
    expect_equal(LinearityApp:::background_comparison_notes(same, 'en'),
                 "No significant differences between the background roles (Tukey's HSD, p ≥ 0.05).")
    p <- LinearityApp:::plot_background_comparison(same, 'ru')
    expect_false(any(vapply(p$layers, function(l) inherits(l$geom, 'GeomSignif'), TRUE)))

    # too few wells: the comparison planned is shown absent
    few <- LinearityApp:::background_comparison(LinearityApp:::background_summary(plate[c(1:3, 7, 10:11), ], 'blank'))
    expect_equal(few$status, 'too_few')
    expect_null(few$pairs)
    expect_match(LinearityApp:::background_comparison_notes(few, 'en'), '^Not compared: fewer than two roles')
    # without a test the wells are still drawn, each over the label of its role, without brackets
    no_test_plot <- function(rows, od = plate$OD) {
        d <- transform(plate, OD = od)[rows, ]
        cmp <- LinearityApp:::background_comparison(LinearityApp:::background_summary(d, 'blank'))
        expect_null(cmp$pairs)
        p <- LinearityApp:::plot_background_comparison(cmp, 'en')
        expect_false(any(vapply(p$layers, function(l) inherits(l$geom, 'GeomSignif'), TRUE)))
        built <- ggplot2::ggplot_build(p)
        expect_equal(nrow(built$data[[1]]), nrow(cmp$points))
        expect_equal(built$layout$panel_params[[1]]$x$get_limits(), cmp$roles)
        cmp$status
    }
    expect_equal(no_test_plot(c(1:3, 7, 10:11)), 'too_few')
    # a single well of each role
    expect_equal(no_test_plot(c(1, 7, 10:11)), 'too_few')
    expect_equal(no_test_plot(c(1:6, 10:11), c(rep(0.05, 3), rep(0.09, 3), plate$OD[7:11])), 'no_variance')
    # a single role on the plate: no comparison planned
    expect_null(LinearityApp:::background_comparison(LinearityApp:::background_summary(plate[c(1:3, 10:11), ], 'blank')))
    data <- load_sample('bca')
    expect_null(LinearityApp:::background_comparison(calculate(data, 'LRM')$background))
})

test_that('a click on the comparison of the background roles excludes a well of any role', {
    conc <- c(0.5, 1, 2, 4, 8)
    data <- data.frame(sample.name = c(rep(NA, 18), 'A'), sample.date = NA,
                       type = c(rep('standard', 10), rep('blank', 3), rep('zero', 3), 'chromogen_blank',
                                'chromogen_blank', 'sample'),
                       conc = c(conc, conc, rep(NA, 9)), dilution = c(rep(NA, 18), 1),
                       OD = c(0.1 * conc + 0.05, 0.1 * conc + 0.052, 0.040, 0.039, 0.041, 0.070, 0.074, 0.069,
                              0.041, 0.044, 0.3))
    data <- check_assay(normalize_table(data))
    shiny::testServer(LinearityApp:::mod_curve_server,
                      args = list(lang = 'en', data = shiny::reactive(data), rounding = rounding_3()), {
        session$setInputs(model = 'LIN', weights = 'none', xtitle = 'x', xunits = '', ytitle = 'y')
        pts <- LinearityApp:::comparison_points(background_compare())
        target <- pts[pts$role == 'zero' & pts$OD == 0.074, ]
        # a click as the browser sends it on a discrete axis: the levels of the roles come along
        px <- function(x) (x - 0.4) / 4.2 * 420
        py <- function(y) 100 - y / 0.1 * 100
        click <- list(x = target$x, y = target$OD,
                      coords_css = list(x = px(target$x), y = py(target$OD)),
                      coords_img = list(x = px(target$x), y = py(target$OD)), img_css_ratio = list(x = 1, y = 1),
                      mapping = list(x = '.data$x', y = '.data$OD'),
                      domain = list(left = 0.4, right = 4.6, bottom = 0, top = 0.1,
                                    discrete_limits = list(x = as.list(background_compare()$roles))),
                      range = list(left = 0, right = 420, bottom = 100, top = 0), log = list(x = NULL, y = NULL))
        session$setInputs(background_compare_click = click)
        expect_equal(clicked()$key, target$key)
        session$setInputs(reason_choice = 'outlier', reason = '', confirm_exclude = 1)
        # the zero calibrator is not ticked: excluded from the comparison, the background is the same
        expect_equal(session$returned$background_exclusions()$key, target$key)
        expect_equal(background_compare()$summary$n[background_compare()$summary$role == 'zero'], 2)
        expect_equal(background_info()$value, 0.04)
    })
})

test_that('the default title of the X axis names the analyte', {
    expect_equal(LinearityApp:::x_axis_default('IL-6', 'en'), 'IL-6 concentration')
    expect_equal(LinearityApp:::x_axis_default(' IL-6 ', 'ru'), 'Концентрация IL-6')
    expect_equal(LinearityApp:::x_axis_default('', 'en'), 'Concentration')
    expect_equal(LinearityApp:::x_axis_default(NULL, 'ru'), 'Концентрация')
})

test_that('the imported table shows the concentrations and dilutions without trailing zeros', {
    expect_equal(LinearityApp:::plain_numbers(c(1000, 2, 0.0625, NA, 1000 / 3)),
                 c('1000', '2', '0.0625', NA, '333.333'))
    type <- shiny::reactiveVal('ich_m10')
    shiny::testServer(LinearityApp:::mod_import_server, args = list(lang = 'en', type = type), {
        session$setInputs(analyte = 'NO2')
        session$setInputs(file = list(datapath = sample_path('griess.xlsx'), name = 'griess.xlsx'))
        html <- output$table
        expect_false(grepl('[0-9][.]0000<', html))
        expect_match(output$table_title$html, 'class="import-table-title">Well data<', fixed = TRUE)
    })
})

test_that('the export buttons of the report have the colour of their file', {
    expect_match(as.character(LinearityApp:::export_button_ui('pdf', 'PDF', 'file-pdf', TRUE, 'btn-danger')),
                 'btn-danger w-100', fixed = TRUE)
    expect_match(as.character(LinearityApp:::export_button_ui('x', 'Excel', 'file-excel', FALSE, 'btn-success')),
                 'btn-success w-100 export-locked', fixed = TRUE)
    expect_match(as.character(LinearityApp:::export_button_ui('w', 'Word', 'file-word', TRUE)), 'btn-primary w-100',
                 fixed = TRUE)
})

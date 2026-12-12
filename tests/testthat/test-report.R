make_report <- function(lang, ...) {
    r <- calculate(load_sample('griess'), 'QRM')
    path <- tempfile(fileext = '.docx')
    save_report(path,
                date = '2026-11-14',
                title = 'Test report',
                ...,
                plot = get_plots(r, plot.theme = report_theme(), lang = lang),
                method = tr('model.QRM', lang),
                scale = tr('scale.log', lang),
                model_table = get_coef_ci(r$model_direct, signif, 3),
                result_table = localize_result(r$result, lang),
                means_table = aggregate_result(r$result),
                notes = message_text(r$notes, lang),
                diagnostics = LinearityApp:::report_run_diagnostics(r, lang = lang),
                lang = lang)
    officer::docx_summary(officer::read_docx(path))$text
}

# Text of the page header of a Word file
header_text <- function(path) {
    files <- utils::unzip(path, list = TRUE)$Name
    xml <- vapply(grep('^word/header[0-9]*[.]xml$', files, value = TRUE), function(f) {
        con <- unz(path, f)
        on.exit(close(con))
        paste(readLines(con, warn = FALSE, encoding = 'UTF-8'), collapse = '')
    }, '')
    paste(regmatches(xml, gregexpr('(?<=>)[^<]+(?=</w:t>)', xml, perl = TRUE))[[1]], collapse = '')
}

test_that('Word report is generated with a warnings section', {
    text <- make_report('en')
    expect_true('Warnings' %in% text)
    expect_true(any(grepl('OD <= blank', text, fixed = TRUE)))
    expect_true(any(grepl(tr('model.QRM', 'en'), text, fixed = TRUE)))
})

test_that('the head of the report has the date and the title, the page header the operator and the plate', {
    diagnostics <- LinearityApp:::report_run_diagnostics(calculate(load_sample('bca'), 'QRM'))
    blocks <- function(operator, plate, lang = 'en') {
        LinearityApp:::report_blocks('short', date = '2026-11-14', title = 'Test report', method = 'm',
                                     model_table = data.frame(), result_table = data.frame(), diagnostics = diagnostics,
                                     operator = operator, plate = plate, lang = lang)
    }
    b <- blocks('I. Smirnov', 'P-07')
    expect_equal(vapply(b[1:3], `[[`, '', 'type'), c('page_header', 'date', 'title'))
    expect_equal(vapply(b[[1]]$items, function(i) paste0(i$label, i$value), ''), c('Operator: I. Smirnov', 'Plate: P-07'))
    path <- tempfile(fileext = '.docx')
    LinearityApp:::write_report(b, path, get_plots(calculate(load_sample('bca'), 'QRM')))
    expect_equal(officer::docx_summary(officer::read_docx(path))$text[1:2], c('14.11.2026', 'Test report'))
    expect_equal(gsub('[[:space:]]+', ' ', header_text(path)), 'Operator: I. Smirnov Plate: P-07')
    # empty fields are left out; without both there is no page header
    b <- blocks('  ', 'P-07', 'ru')
    expect_equal(vapply(b[[1]]$items, `[[`, '', 'label'), tr('report.plate_label', 'ru'))
    expect_false(any(vapply(blocks('', NULL), `[[`, '', 'type') == 'page_header'))
})

test_that('Word report headings follow the language', {
    text <- make_report('ru')
    expect_true(tr('report.section_warnings', 'ru') %in% text)
    expect_true(any(grepl(tr('model.QRM', 'ru'), text, fixed = TRUE)))
    expect_true(any(grepl(tr('flag.below', 'ru'), text, fixed = TRUE)))
})

report_args <- function(lang = 'en') {
    r <- calculate(check_assay(read_assay(sample_path('bca_plate.xlsx'))), 'QRM')
    list(date = '2026-11-14', title = 'Plate 1\nOperator: A. B.',
         method = tr('model.QRM', lang), scale = tr('scale.log', lang), weights = 'None',
         model_table = get_coef_ci(r$fit), result_table = localize_result(r$result, lang),
         means_table = aggregate_result(r$result), qc_table = NULL,
         exclusions = data.frame(key = character(0)), comparison = comparison_table(compare_models(r$standard_data), lang),
         quality = list(summary = LinearityApp:::quality_summary(r, lang), tables = quality_tables(r$quality, lang)),
         notes = c('note one'), lang = lang, diagnostics = LinearityApp:::report_run_diagnostics(r, lang = lang))
}

test_that('short and detailed reports have different sections', {
    args <- report_args()
    short <- do.call(LinearityApp:::report_blocks, c(list('short'), args))
    detailed <- do.call(LinearityApp:::report_blocks, c(list('detailed'), args))
    headings <- function(blocks) {
        vapply(Filter(function(b) b$type %in% c('heading', 'subheading'), blocks), `[[`, '', 'text')
    }
    expect_equal(headings(short), c('Standard curve', 'Result', 'Result summary', 'Technical replicates',
                                    'Agreement between sample dilutions'))
    expect_true(all(c('Analysis parameters', 'Standard curve', 'Comparison of models', 'Quality of the run',
                      'Standards (level means)', 'Dilution linearity', 'Result', 'Result summary',
                      'Technical replicates', 'Warnings') %in% headings(detailed)))
    # without the exploration mode the tables have no captions
    expect_false(any(vapply(short, `[[`, '', 'type') == 'caption'))
    # the empty exclusions table is left out
    expect_false('Excluded standard points' %in% headings(detailed))
    expect_equal(sum(vapply(short, function(b) b$type == 'plot', TRUE)), 1)

    path <- tempfile(fileext = '.docx')
    LinearityApp:::write_report(short, path, get_plots(calculate(load_sample('bca'), 'QRM')))
    text <- officer::docx_summary(officer::read_docx(path))$text
    expect_true('Technical replicates' %in% text)
    expect_false('Quality of the run' %in% text)
    # the title keeps its lines
    expect_true(any(grepl('Plate 1', text, fixed = TRUE) & grepl('Operator', text, fixed = TRUE)))
})

test_that('the report states that the model was refitted and compares it with the original', {
    data <- check_assay(read_assay(sample_path('bca_plate.xlsx')))
    r <- calculate(data, 'QRM', exclude = data.frame(key = 'B1', reason = 'bubble'))
    args <- report_args()
    args$model_table <- get_coef_ci(r$fit)
    args$exclusions <- exclusions_table(r$exclusions, 'en')
    args$exclusion_effect <- LinearityApp:::exclusion_effect_tables(r$exclusion_effect, 'en')
    texts <- function(blocks) unlist(lapply(blocks, function(b) b$text))
    short <- do.call(LinearityApp:::report_blocks, c(list('short'), args))
    # the short report names the excluded wells under the coefficients, without the note on the refit
    expect_false(any(grepl('refitted without', texts(short), fixed = TRUE)))
    i <- which(vapply(short, function(b) identical(b$label, 'Excluded wells: '), TRUE))
    expect_equal(short[[i]]$value, 'B1')
    expect_equal(unname(as.list(short[[i - 1]]$data)), unname(as.list(args$model_table)))
    expect_equal(names(short[[i - 1]]$data), c('Coefficient', 'Estimate', 'CI lower', 'CI upper'))
    expect_false('Effect of the excluded points' %in% texts(short))

    detailed <- do.call(LinearityApp:::report_blocks, c(list('detailed'), args))
    expect_true(any(grepl('refitted without 1 standard point', texts(detailed), fixed = TRUE)))
    expect_true(all(c('Excluded standard points', 'Effect of the excluded points', 'Back-calculated standards',
                      'Back-calculation errors') %in% texts(detailed)))
    tables <- Filter(function(b) b$type == 'table', detailed)
    expect_true(any(vapply(tables, function(b) identical(names(b$data), c('Coef', 'Original', 'Refitted')), TRUE)))

    path <- tempfile(fileext = '.docx')
    LinearityApp:::write_report(detailed, path, get_plots(r, show_original = FALSE))
    text <- officer::docx_summary(officer::read_docx(path))$text
    expect_true('Effect of the excluded points' %in% text)
})

test_that('in the exploration mode the wells give a table of C and one of C.est', {
    wells <- data.frame(well = 'A1', id = 'X1', sample.name = 'P1', note = 'n', dilution = 2, OD = 1, OD.corrected = 0.9,
                        conc = 10, conc.est = 10, conc.lower = 9, conc.upper = 11, flag = 'OK',
                        value.source = 'Interpolated', included = 'Yes')
    tables <- LinearityApp:::report_result_tables(wells)
    expect_equal(names(tables$result),
                 c('well', 'id', 'sample.name', 'note', 'dilution', 'OD', 'OD.corrected', 'conc', 'flag', 'included'))
    expect_equal(names(tables$estimates), c('well', 'id', 'sample.name', 'note', 'dilution', 'conc.est', 'conc.lower',
                                            'conc.upper', 'flag', 'value.source'))
    # without the exploration mode one table, as before
    one <- LinearityApp:::report_result_tables(wells[, setdiff(names(wells), 'conc.est')])
    expect_null(one$estimates)
    expect_equal(names(one$result), LinearityApp:::result_columns(setdiff(names(wells), 'conc.est')))
})

test_that('the short report gives the units, the fit, the status of the calibration, the QC and the tables of C and C.est', {
    r <- calculate(check_assay(read_assay(sample_path('bca_plate.xlsx'))), 'QRM', extrapolate = c('below', 'above'))
    wells <- LinearityApp:::report_result_tables(localize_result(r$result, 'en'))
    qc <- data.frame(ID = 'QC-L', Accepted = '✓')
    estimates <- sample_tables(assess_estimates(r$result, r$calibration_range, r$quality$criteria),
                               r$quality$criteria, 'en')
    args <- utils::modifyList(report_args(), list(
        units = 'nM', calibration_status = LinearityApp:::verdict_text(r, 'en', 'nM'),
        equation = model_equation_text(r$fit), curve_stats = LinearityApp:::curve_stat_lines(r, 'en'),
        exploration = LinearityApp:::exploration_lines(r, 'en', 'nM'),
        result_table = abbreviate_columns(wells$result), est_table = abbreviate_columns(wells$estimates),
        est_means_table = NULL, quality = list(tables = list(qc = qc)),
        diagnostics = LinearityApp:::report_run_diagnostics(r)))
    short <- do.call(LinearityApp:::report_blocks, c(list('short'), args))
    texts <- vapply(short, function(b) if (is.null(b$text)) '' else b$text, '')
    types <- vapply(short, `[[`, '', 'type')
    # the first page: the diagnostics with the units and the status of the calibration, the plot and
    # the statistics of the fit under it
    br <- which(types == 'page_break')
    expect_length(br, 1)
    rows <- Filter(function(b) isTRUE(b$status), short)[[1]]$items
    values <- stats::setNames(vapply(rows, `[[`, '', 'value'), vapply(rows, `[[`, '', 'label'))
    expect_equal(values[['Units']], 'nM')
    expect_match(values[['Calibration']], '^Passed \u00b7 [0-9]+/[0-9]+ levels \u00b7 .* nM')
    plot <- which(types == 'plot')
    expect_lt(plot, br)
    expect_equal(types[plot + 1], 'metrics')
    expect_match(texts[plot + 1], sprintf('R\u00b2: %.4f', r$quality$curve$r2), fixed = TRUE)
    expect_match(texts[plot + 1], 'Mean |error|: [0-9.]+%')
    # then the equation without the statistics of the first page, the exploratory values with the result
    params <- Filter(function(b) b$type == 'params', short[-seq_len(br)])
    labels <- unlist(lapply(params, function(b) vapply(b$items, `[[`, '', 'label')))
    expect_true('Model equation: ' %in% labels)
    expect_false(any(c('Concentration units: ', 'R\u00b2: ', 'Mean |error|: ') %in% labels))
    explored <- which(vapply(short, function(b) {
        identical(b$type, 'params') && 'Extrapolation (C.est): ' %in% vapply(b$items, `[[`, '', 'label')
    }, TRUE))
    expect_length(explored, 1)
    expect_gt(explored, which(texts == 'Result'))
    # a QC level not on the first page (the QC are not in the design of the run) comes before the result
    expect_true(which(texts == 'Quality controls') < which(texts == 'Result'))
    # each table of results (wells, technical replicates, dilutions) is given for C, then for C.est, under a
    # caption; the technical replicates and the dilutions in the result summary
    expect_equal(texts[types == 'heading'], c('Standard curve', 'Quality controls', 'Result',
                                              'Result summary'))
    expect_equal(texts[types == 'subheading'], c('Technical replicates', 'Agreement between sample dilutions'))
    expect_equal(texts[types == 'caption'], rep(c('Samples (C)', 'Exploratory values (C.est)'), 3))
    expect_equal(types[which(types == 'caption') + 1][c(1, 3, 5)], rep('table', 3))
    tables <- Filter(function(b) b$type == 'table', short)
    expect_true(any(vapply(tables, function(b) identical(names(b$data), names(abbreviate_columns(wells$estimates))), TRUE)))
    expect_false(any(vapply(tables, function(b) all(c('C', 'C.est') %in% names(b$data)), TRUE)))
    # an analysis without exploratory values beyond the sample result says so
    expect_true(tr('report.estimates_same', 'en') %in% texts)
    expect_equal(sum(texts == tr('report.estimates_note', 'en')), 1)

    # in Word the parameters keep their labels on one line: the column of the labels fits the longest
    ft <- LinearityApp:::report_params_flextable(params[[length(params)]]$items)
    expect_equal(ft$properties$layout, 'fixed')
    path <- tempfile(fileext = '.docx')
    LinearityApp:::write_report(short, path, get_plots(r))
    text <- officer::docx_summary(officer::read_docx(path))$text
    expect_true(all(c('Samples (C)', 'Exploratory values (C.est)', 'Quality controls', 'Result summary') %in% text))
    # a caption: italic, not bold, centred
    paragraphs <- strsplit(as.character(officer::docx_body_xml(officer::read_docx(path))), '</w:p>', fixed = TRUE)[[1]]
    caption <- paragraphs[grepl('>Samples (C)</w:t>', paragraphs, fixed = TRUE)][1]
    expect_match(caption, '<w:jc w:val="center"/>', fixed = TRUE)
    expect_match(caption, '<w:i w:val="true"/>', fixed = TRUE)
    expect_match(caption, '<w:b w:val="false"/>', fixed = TRUE)

    # the detailed report splits the table of the wells too, and has the result summary
    detailed <- do.call(LinearityApp:::report_blocks, c(list('detailed'), args))
    captions <- vapply(Filter(function(b) b$type == 'caption', detailed), `[[`, '', 'text')
    expect_true(all(c('Samples (C)', 'Exploratory values (C.est)') %in% captions))
    expect_true('Result summary' %in% vapply(Filter(function(b) b$type == 'heading', detailed), `[[`, '', 'text'))
})

test_that('the criteria of a custom type of analysis end the report as a table', {
    cr <- qc_criteria(std_bias = 10, singlets = FALSE, single_replicate = 'withhold')
    tab <- LinearityApp:::criteria_table(cr, 'en')
    expect_equal(names(tab), c('Group', 'Criterion', 'Value'))
    # every limit and rule of the editor, under its group
    expect_equal(nrow(tab), nrow(LinearityApp:::criteria_fields()) + 5)
    expect_equal(unique(tab$Group), c('Standards', 'Replicates', 'Quality controls (QC)', 'Dilution linearity'))
    expect_equal(tab$Value[tab$Criterion == 'Bias, \u00b1%' & tab$Group == 'Standards'], '10')
    expect_equal(tab$Value[tab$Criterion == tr('crit.singlets', 'en')], tr('crit.singlets_reject', 'en'))
    expect_equal(tab$Value[tab$Criterion == tr('crit.single_replicate', 'en')], tr('crit.single_replicate_withhold', 'en'))
    expect_equal(LinearityApp:::criteria_table(cr, 'ru')[[1]][1], tr('crit.group_standards', 'ru'))

    args <- report_args()
    for (type in c('short', 'detailed')) {
        blocks <- do.call(LinearityApp:::report_blocks, c(list(type), args, list(criteria = cr)))
        types <- vapply(blocks, `[[`, '', 'type')
        at <- which(vapply(blocks, function(b) identical(b$text, 'Acceptance criteria: Custom'), TRUE))
        expect_length(at, 1)
        # after the legend of the codes, the table with its groups merged
        expect_lt(which(types == 'legend'), at)
        expect_equal(blocks[[at + 1]]$merge, 1)
        expect_identical(blocks[[at + 1]]$data, tab)
        expect_false(any(vapply(do.call(LinearityApp:::report_blocks, c(list(type), args)),
                                function(b) identical(b$text, 'Acceptance criteria: Custom'), TRUE)))
    }
    path <- tempfile(fileext = '.docx')
    LinearityApp:::write_report(blocks, path, get_plots(calculate(load_sample('bca'), 'QRM')))
    expect_true('Acceptance criteria: Custom' %in% officer::docx_summary(officer::read_docx(path))$text)
})

test_that('the preview shows the blocks and cuts long tables', {
    args <- report_args()
    blocks <- do.call(LinearityApp:::report_blocks, c(list('short'), args))
    html <- as.character(LinearityApp:::report_preview(blocks, shiny::div(id = 'plot-here'), 'en', max_rows = 5))
    expect_match(html, 'report-page', fixed = TRUE)
    expect_match(html, 'plot-here', fixed = TRUE)
    expect_match(html, '<div>Operator: A. B.</div>', fixed = TRUE)
    expect_match(html, sprintf('... and %d more rows', nrow(args$result_table) - 5), fixed = TRUE)
})


test_that('the scale is stated in the detailed report only, the weighting when given', {
    args <- report_args()
    labels <- function(type, ...) {
        b <- do.call(LinearityApp:::report_blocks, utils::modifyList(c(list(type), args), list(...)))
        names(report_values(b))
    }
    # the short report gives the weighting in the row of the model of its first page
    model_row <- function(...) {
        b <- do.call(LinearityApp:::report_blocks, utils::modifyList(c(list('short'), args), list(...)))
        report_values(b)[['Model / weighting']]
    }
    expect_false('Scale: ' %in% labels('short'))
    expect_true('Scale: ' %in% labels('detailed'))
    expect_false('Weighting: ' %in% labels('short'))
    expect_match(model_row(), '\u00b7 None \u00b7', fixed = TRUE)
    args$weights <- NULL
    expect_match(model_row(), '\u00b7 unweighted \u00b7', fixed = TRUE)
    expect_false('Weighting: ' %in% labels('detailed'))
})

test_that('the report tables have compact codes, explained in the legend', {
    table <- data.frame(sample = c('a', 'b', 'c', 'd'), RS = c('OK', 'Above', 'Missing OD', 'Below; OD <= blank'),
                        VS = c('Interp', 'None', 'None', 'Extrap'), Inc = c('Yes', 'No', 'No', 'No'))
    coded <- LinearityApp:::report_codes(table, 'en')
    expect_equal(coded$data$RS, c('OK', 'A', 'M', 'B; BL'))
    expect_equal(coded$data$VS, c('I', '\u2013', '\u2013', 'E'))
    expect_equal(coded$data$Inc, c('Y', 'N', 'N', 'N'))
    legend <- LinearityApp:::report_legend(list(coded), 'en')
    # the codes used, in a fixed order, OK needs no explanation
    expect_match(legend, 'RS \u2013 Range status: position against the accepted range, or why it cannot be determined (A \u2013 Above, B \u2013 Below, M \u2013 Missing OD, BL \u2013 OD <= blank)',
                 fixed = TRUE)
    expect_match(legend, 'VS \u2013 Value source (I \u2013 interpolated, E \u2013 extrapolated, \u201c\u2013\u201d \u2013 no estimate)',
                 fixed = TRUE)
    expect_match(legend, 'Inc \u2013 Included in sample result under the selected rule (Y \u2013 Yes, N \u2013 No)',
                 fixed = TRUE)
    # the same codes in Russian, explained in Russian
    ru <- LinearityApp:::report_codes(transform(table, RS = translate_flags(c('OK', '> ULOQ', 'Missing OD', '< LLOQ'), 'ru'),
                                                Inc = c('Да', 'Нет', 'Нет', 'Нет')), 'ru')
    expect_equal(ru$data$RS, c('OK', 'A', 'M', 'B'))
    expect_equal(ru$data$Inc, c('Y', 'N', 'N', 'N'))
    expect_match(LinearityApp:::report_legend(list(ru), 'ru'), 'A \u2013 Выше', fixed = TRUE)
    # in the blocks of the report and its legend
    args <- report_args()
    args$result_table <- table
    blocks <- do.call(LinearityApp:::report_blocks, c(list('short'), args))
    result <- Filter(function(b) b$type == 'table' && 'RS' %in% names(b$data), blocks)[[1]]$data
    expect_equal(result$RS, coded$data$RS)
    expect_match(Filter(function(b) b$type == 'legend', blocks)[[1]]$text, 'A \u2013 Above', fixed = TRUE)
})

test_that('numbers in the report tables have no trailing zeros', {
    x <- data.frame(C = c(1230, 1540.5, NA), OD = c(2.748, 0.05, 1e-5), name = c('a', NA, 'c'))
    text <- LinearityApp:::report_table_text(x)
    expect_equal(text$C, c('1230', '1540.5', ''))
    expect_equal(text$OD, c('2.748', '0.05', '0.00001'))
    expect_equal(text$name, c('a', '', 'c'))
})

test_that('the Word tables use Aptos Narrow with thin lines and shaded alternate rows', {
    path <- tempfile(fileext = '.docx')
    blocks <- list(list(type = 'table', data = data.frame(C = c(1230, 1540, 1600), RS = c('OK', 'A', 'B'))))
    LinearityApp:::write_report(blocks, path, NULL)
    con <- unz(path, 'word/document.xml')
    xml <- paste(readLines(con, warn = FALSE, encoding = 'UTF-8'), collapse = '')
    close(con)
    expect_match(xml, 'w:ascii="Aptos Narrow"', fixed = TRUE)
    expect_match(xml, 'w:fill="F2F2F2"', fixed = TRUE)
    expect_false(grepl('w:sz="8"', xml, fixed = TRUE))
    expect_match(xml, '<w:t xml:space="preserve">1230</w:t>', fixed = TRUE)
    # numbers given as text are aligned to the right too, dates are not
    ft <- LinearityApp:::report_flextable(data.frame(Mean = c('1570', '', '47.3'), Date = c('02.12.2026', '', ''),
                                                     ID = c('X1', 'X2', 'X3')))
    expect_equal(unname(unlist(ft$body$styles$pars$text.align$data[1, ])), c('right', 'left', 'left'))
    # A4 with margins of 2, 2.5 and 1.5 cm
    page <- regmatches(xml, regexpr('<w:sectPr>.*</w:sectPr>', xml))
    for (attr in c('w:h="16838"', 'w:w="11906"', 'w:top="1134"', 'w:bottom="1417"', 'w:left="850"', 'w:right="850"')) {
        expect_match(page, attr, fixed = TRUE)
    }
})


test_that('the precision and the verdict on the dilutions are shortened, with the codes in the legend', {
    reps <- data.frame(Sample = c('P01', 'P08', 'P09', 'P11'), Precision = c('OK', 'No result (Below)',
                       'No result (No solution; Above)', 'Not assessable'))
    coded <- LinearityApp:::report_codes(reps, 'en')
    expect_equal(coded$data$Precision, c('OK', '– (B)', '– (NS; A)', 'n/a'))
    dil <- data.frame(Sample = c('P01', 'P05', 'P10'), Accepted = c('✓', '✗ CV, deviation', 'No result'))
    expect_equal(LinearityApp:::report_codes(dil, 'en')$data$Accepted, c('✓', '✗ CV, deviation', '–'))
    results <- LinearityApp:::report_codes(data.frame(RS = 'OK'), 'en')
    legend <- LinearityApp:::report_legend(list(results, coded), 'en')
    # the codes of the range status used in the precision are explained with those of RS
    expect_match(legend, 'RS – Range status: position against the accepted range, or why it cannot be determined (A – Above, B – Below, NS – No solution)', fixed = TRUE)
    expect_match(legend, '; – (…) – no result, with the range status of its wells in RS codes; n/a – not assessable.', fixed = TRUE)
    ru <- stats::setNames(data.frame(c('Нет результата (Выше)', 'Не оценивается')), tr('col.precision', 'ru'))
    expect_equal(LinearityApp:::report_codes(ru, 'ru')$data[[1]], c('– (A)', 'n/a'))
})

test_that('the short report has the agreement between dilutions and the parameters as aligned blocks', {
    args <- report_args()
    args$quality$tables$dilution <- data.frame(Sample = c('a', 'b'), Accepted = c('✓', 'Not assessable'))
    short <- do.call(LinearityApp:::report_blocks, c(list('short'), args))
    texts <- unlist(lapply(short, `[[`, 'text'))
    expect_true('Agreement between sample dilutions' %in% texts)
    i <- which(vapply(short, function(b) identical(b$text, 'Agreement between sample dilutions'), TRUE))
    expect_equal(short[[i + 1]]$data$Accepted, c('✓', 'n/a'))
    params <- Filter(function(b) b$type == 'params', short)
    expect_equal(vapply(params[[1]]$items, `[[`, '', 'label'),
                 c('Run status', 'Background', 'Calibration', 'Model / weighting', 'Units', 'Quality controls',
                   'Samples with a result'))
    # in Word: a table without lines and without a header
    path <- tempfile(fileext = '.docx')
    LinearityApp:::write_report(short, path, get_plots(calculate(load_sample('bca'), 'QRM')))
    text <- officer::docx_summary(officer::read_docx(path))
    cells <- text$text[text$content_type == 'table cell']
    expect_true('Model / weighting' %in% cells)
    expect_false(any(c('Criterion', 'Run diagnostics') %in% text$text))
    # the coefficients are centred and as wide as their content
    coefs <- Filter(function(b) identical(b$type, 'table') && 'Estimate' %in% names(b$data), short)[[1]]
    expect_equal(coefs$align, 'center')
    expect_equal(coefs$width, 0)
    expect_true(any(startsWith(cells, tr('model.QRM', 'en'))))
    expect_true('Agreement between sample dilutions' %in% text$text)
})

test_that('the diagnostic page reports run and QC decisions separately', {
    result <- list(quality = list(accepted = FALSE, background = 'ok',
                                  qc = list(accepted = FALSE, wells = data.frame(pass = c(TRUE, TRUE, FALSE)))))
    result$fit <- list(log_scale = TRUE)
    d <- LinearityApp:::report_run_diagnostics(result, 'ich_m10')
    expect_equal(list(d$run, d$qc, d$qc_pass, d$qc_total), list('failed', 'failed', 2L, 3L))
    result$quality$accepted <- TRUE
    result$quality$qc <- NULL
    # a run without QC in its design is accepted on its calibration
    d0 <- LinearityApp:::report_run_diagnostics(result, 'colorimetric')
    expect_identical(d0$run, 'passed')
    expect_identical(d0$qc, 'not_planned')
    expect_identical(LinearityApp:::report_diagnostic_rows(d0, NULL, '4PL', NULL, NULL, NULL, NULL, 'en')[[6]]$value,
                     'Not in the design')
    result$quality$accepted <- FALSE
    result$quality$background <- 'unavailable'
    expect_identical(LinearityApp:::report_run_diagnostics(result)$run, 'not_assessed')

    cal <- list(title = 'Calibration accepted', head = 'Accepted calibration range: 7.81\u20131000 pg/mL.')
    qct <- data.frame(ID = 'QC-H', Accepted = 'X')
    args <- list(date = '2026-12-08', title = 'Test', method = '4PL',
                 model_table = NULL, result_table = data.frame(Sample = 'P1'),
                 quality = list(tables = list(qc = qct)), calibration_status = cal, diagnostics = d)
    short <- do.call(LinearityApp:::report_blocks, c(list('short'), args))
    types <- vapply(short, `[[`, '', 'type')
    br <- which(types == 'page_break')
    expect_length(br, 1)
    first <- short[seq_len(br - 1L)]
    block <- Filter(function(b) isTRUE(b$status), first)[[1]]
    expect_identical(first[[which(vapply(first, function(b) isTRUE(b$status), TRUE)) - 1L]]$type, 'title')
    values <- stats::setNames(vapply(block$items, `[[`, '', 'value'), vapply(block$items, `[[`, '', 'label'))
    expect_match(values[['Calibration']], 'Calibration accepted', fixed = TRUE)
    expect_match(values[['Run status']], 'Failed · for review only', fixed = TRUE)
    expect_identical(values[['Quality controls']], 'Failed · 2/3 wells within limits')
    expect_identical(values[['Model / weighting']], '4PL · unweighted · residuals: log₁₀(OD)')
    expect_true(any(vapply(first, function(b) identical(b$data, qct), TRUE)))
    qc_first <- Filter(function(b) identical(b$data, qct), first)
    expect_identical(qc_first[[1]]$width, 1)
    expect_true(any(types[seq_len(br)] == 'plot'))
    expect_identical(values[['Units']], 'Not specified')
    expect_identical(LinearityApp:::report_status_parts(block$items[[1]])$label, 'Failed')
    expect_false(any(types[-seq_len(br)] == 'plot'))

    args$quality$tables$qc <- qct[rep(1L, 7L), , drop = FALSE]
    long_qc <- do.call(LinearityApp:::report_blocks, c(list('short'), args))
    br <- which(vapply(long_qc, `[[`, '', 'type') == 'page_break')
    expect_true(any(vapply(long_qc[-seq_len(br)], function(b) identical(b$data, args$quality$tables$qc),
                           TRUE)))
})

test_that('the Word report numbers its pages with fields of the current and the total page', {
    b <- LinearityApp:::report_blocks('detailed', date = '2026-12-08', title = 'Test', method = '4PL',
                                      model_table = NULL, result_table = NULL,
                                      diagnostics = LinearityApp:::report_run_diagnostics(
                                          calculate(load_sample('bca'), 'QRM')))
    f <- tempfile(fileext = '.docx')
    on.exit(unlink(f))
    LinearityApp:::write_report(b, f, ggplot2::ggplot())
    footer <- grep('^word/footer[0-9]+\\.xml$', utils::unzip(f, list = TRUE)$Name, value = TRUE)
    expect_length(footer, 1)
    xml <- paste(readLines(unz(f, footer), warn = FALSE), collapse = '')
    expect_match(xml, '>PAGE<', fixed = TRUE)
    expect_match(xml, '>NUMPAGES<', fixed = TRUE)
    expect_match(xml, '> / <|>/<', perl = TRUE)
})

test_that('diagnostics count original samples, not dilutions, wells, or exploratory results', {
    wells <- data.frame(sample.name = rep(LETTERS[1:6], each = 2),
                        dilution = rep(c(1, 10), 6),
                        conc = c(10, 9, 10, 11, 10, NA, NA, NA, 10, NA, 5, NA),
                        conc.est = c(10, 9, 10, 11, 10, 7, 2, 3, 10, 7, 5, 4))
    # the sets of the result summary, one per sample and dilution, of two wells each
    sets <- data.frame(sample.name = wells$sample.name, dilution = wells$dilution, n = 2,
                       n.quantified = c(2, 2, 2, 2, 1, 0, 0, 0, 2, 0, 1, 0),
                       mean = c(10, 9, 10, 11, 10, NA, NA, NA, 10, NA, NA, NA),
                       cv.status = c(rep('ok', 4), rep('not_assessable', 4), 'ok', rep('not_assessable', 3)))
    assessed <- list(sets = sets, dilution = data.frame(sample.name = c('A', 'B'), pass = c(TRUE, FALSE)))
    # A counts once over its two dilutions, B has dilutions that disagree, C one replicate reported
    # (the rule "report"), D only exploratory values, E one dilution with a result, F one replicate
    # withheld (the rule "withhold": no mean)
    count <- LinearityApp:::report_sample_counts
    result <- count(wells, assessed, 'passed')
    expect_equal(result[c('total', 'qualified')], list(total = 6L, qualified = 3L))
    expect_equal(as.integer(result$reasons[c('no_value', 'single', 'dilutions')]), c(1L, 1L, 1L))
    expect_equal(sum(result$reasons), 3L)
    # a run not accepted reports no sample
    expect_equal(count(wells, assessed, 'failed'), list(total = 6L, qualified = NULL))
    expect_equal(count(wells, assessed, 'not_assessed'), list(total = 6L, qualified = NULL))
    sets$cv.status[sets$sample.name == 'E'] <- 'high_cv'
    assessed$sets <- sets
    result <- count(wells, assessed, 'passed')
    expect_equal(result[c('total', 'qualified')], list(total = 6L, qualified = 2L))
    expect_equal(as.integer(result$reasons['precision']), 1L)
    # a design without technical replicates: every sample of one well with a value counts
    one <- sets[sets$dilution == 1, ]
    one$n <- 1
    one$n.quantified <- ifelse(is.na(one$mean), 0, 1)
    one$cv.status <- 'not_assessable'
    single <- count(wells[wells$dilution == 1, ], list(sets = one), 'passed')
    expect_equal(single$qualified, 4L)
    expect_equal(names(single$reasons), 'no_value')
})


test_that('report diagnoses failed levels using the configured minimum, not the aggregate alone', {
    q <- list(background = 'ok', accepted = FALSE, calibration = list(accepted = TRUE),
              qc = list(accepted = FALSE, wells = data.frame(pass = rep(c(TRUE, FALSE), c(6, 3))),
                        levels = data.frame(id = c('QC-L', 'QC-M', 'QC-H'), n = 3, n.pass = c(3, 3, 0),
                                            pass = c(TRUE, TRUE, FALSE))),
              criteria = qc_criteria())
    d <- LinearityApp:::report_run_diagnostics(list(quality = q))
    rows <- LinearityApp:::report_diagnostic_rows(d, NULL, '4PL', NULL, 'pg/mL',
                                                  list(status = 'none'), NULL, 'en')
    values <- stats::setNames(vapply(rows, `[[`, '', 'value'), vapply(rows, `[[`, '', 'label'))
    expect_identical(values[['Quality controls']], 'Failed · 6/9 wells within limits · QC-H 0/3 (min. 2)')
    expect_identical(values[['Background']], 'Not subtracted')
    q$calibration$accepted <- FALSE
    q$standards <- data.frame(pass = c(FALSE, FALSE, TRUE), status = c('fail', 'outside_interval', 'pass'),
                              bias = c(25, 1, 1), bias.limit = 20, calc.cv = c(30, NA, 1), cv.limit = 20)
    d <- LinearityApp:::report_run_diagnostics(list(quality = q))
    expect_identical(d$qc, 'not_assessed')
    expect_equal(d$calibration_failures, c(bias = 1, precision = 1, range = 1))
})


test_that('first-page status color preserves the plain explanation in preview and Word', {
    params <- list(type = 'params', status = TRUE, items = list(
        list(label = 'Calibration', value = 'Passed · 8/8', status = 'passed', status_text = 'Passed'),
        list(label = 'QC', value = 'Failed · QC-H 0/3', status = 'failed', status_text = 'Failed'),
        list(label = 'Run', value = 'Not assessed', status = 'not_assessed', status_text = 'Not assessed')
    ))
    blocks <- list(params)
    html <- as.character(LinearityApp:::report_preview(blocks, NULL))
    expect_match(html, 'color: #146C43', fixed = TRUE)
    expect_match(html, 'color: #B42318', fixed = TRUE)
    expect_match(html, 'QC-H 0/3', fixed = TRUE)
    expect_null(LinearityApp:::report_status_parts(params$items[[3]]))
    path <- tempfile(fileext = '.docx')
    on.exit(unlink(path))
    LinearityApp:::write_report(blocks, path, NULL)
    xml <- xml2::read_xml(unz(path, 'word/document.xml'))
    ns <- xml2::xml_ns(xml)
    for (case in list(c('Passed', '146C43'), c('Failed', 'B42318'))) {
        node <- xml2::xml_find_first(xml, sprintf('//w:r[w:t="%s"]/w:rPr/w:color', case[[1]]), ns)
        expect_identical(xml2::xml_attr(node, 'val'), case[[2]])
    }
})

test_that('the three calibration metrics share one line directly below the diagnostic plots', {
    r <- calculate(load_sample('griess'), 'QRM')
    d <- LinearityApp:::report_run_diagnostics(r)
    full <- LinearityApp:::curve_stat_lines(r)
    expect_equal(d$curve_metrics[1:2], full[1:2])
    args <- list(date = '2026-12-09', title = 'Demo', method = 'QRM',
                 model_table = NULL, result_table = NULL, diagnostics = d, curve_stats = full)
    brief <- do.call(LinearityApp:::report_blocks, c(list(type = 'short'), args))
    plot <- which(vapply(brief, function(b) identical(b$type, 'plot'), TRUE))
    expect_equal(brief[[plot]]$height, 3.4)
    metrics <- brief[[plot + 1L]]
    expect_identical(metrics$type, 'metrics')
    for (key in c('R²:', 'Mean |error|:', 'Lack-of-fit:')) expect_match(metrics$text, key, fixed = TRUE)
    # in Word: centred, in 11.5 pt (23 half-points); in the preview: its own class
    path <- tempfile(fileext = '.docx')
    on.exit(unlink(path))
    LinearityApp:::write_report(list(metrics), path, NULL)
    xml <- paste(readLines(unz(path, 'word/document.xml'), warn = FALSE, encoding = 'UTF-8'), collapse = '')
    paragraph <- regmatches(xml, regexpr('<w:p>(?:(?!</w:p>).)*Lack-of-fit(?:(?!</w:p>).)*</w:p>', xml, perl = TRUE))
    expect_match(paragraph, '<w:jc w:val="center"/>', fixed = TRUE)
    expect_match(paragraph, '<w:sz w:val="23"/>', fixed = TRUE)
    expect_match(as.character(LinearityApp:::report_preview(list(metrics), NULL)), 'class="report-metrics"', fixed = TRUE)
    r$lack_of_fit$p <- NA_real_
    compact <- LinearityApp:::curve_stat_lines(r, compact = TRUE)
    expect_identical(compact[[3]]$value, '—')
    expect_false(identical(LinearityApp:::curve_stat_lines(r)[[3]]$value, '—'))
})

test_that('the short report keeps coefficients without repeating first-page calibration metrics', {
    r <- calculate(load_sample('griess'), 'QRM')
    r$lack_of_fit$p <- 0.23
    stats <- LinearityApp:::curve_stat_lines(r)
    args <- list(date = '2026-12-09', title = 'Demo', method = 'QRM', units = 'mg/L', weights = '1/y',
                 model_table = get_coef_ci(r$fit), result_table = NULL, equation = 'model equation',
                 curve_stats = stats, diagnostics = LinearityApp:::report_run_diagnostics(r),
                 at_blank = 'Rule for blank', exploration = list(list(type = 'line', label = 'Exploration: ',
                                                                        value = 'Example')))
    params <- function(blocks) unlist(lapply(Filter(function(x) x$type == 'params', blocks), function(x) {
        vapply(x$items, `[[`, '', 'label')
    }), use.names = FALSE)
    after_break <- function(blocks) {
        br <- which(vapply(blocks, function(x) identical(x$type, 'page_break'), TRUE))
        blocks[-seq_len(br)]
    }
    short <- do.call(LinearityApp:::report_blocks, c(list(type = 'short'), args))
    after <- after_break(short)
    expect_false(any(c('Concentration units: ', 'Calibration method: ', 'Weighting: ',
                       'R²: ', 'Mean |error|: ', 'Lack-of-fit: ') %in% params(after)))
    table <- Filter(function(x) x$type == 'table', after)[[1]]
    expect_identical(names(table$data), c('Coefficient', 'Estimate', 'CI lower', 'CI upper'))
    expect_equal(unname(as.list(table$data)), unname(as.list(args$model_table)))
    expect_true('Model equation: ' %in% params(after))
    result_start <- which(vapply(after, function(x) identical(x$text, 'Result'), TRUE))
    expect_false('Exploration: ' %in% params(after[seq_len(result_start)]))
    expect_true('Exploration: ' %in% params(after[-seq_len(result_start)]))

    r$lack_of_fit$p <- NA_real_
    args$curve_stats <- LinearityApp:::curve_stat_lines(r)
    args$diagnostics <- LinearityApp:::report_run_diagnostics(r)
    after <- after_break(do.call(LinearityApp:::report_blocks, c(list(type = 'short'), args)))
    expect_true('Lack-of-fit: ' %in% params(after))
    expect_false('R²: ' %in% params(after))

    # the short report has its first page only
    args$diagnostics <- NULL
    expect_error(do.call(LinearityApp:::report_blocks, c(list(type = 'short'), args)), 'run diagnostics')
})

test_that('both reports open with the same first page, the analyte first in the diagnostics', {
    args <- c(report_args(), list(analyte = '  IL-6 '))
    first <- function(type) {
        b <- do.call(LinearityApp:::report_blocks, c(list(type), args))
        types <- vapply(b, `[[`, '', 'type')
        b[seq_len(which(types == 'page_break')[1])]
    }
    short <- first('short')
    expect_identical(first('detailed'), short)
    rows <- Filter(function(b) isTRUE(b$status), short)[[1]]$items
    expect_equal(c(rows[[1]]$label, rows[[1]]$value), c('Analyte', 'IL-6'))
    expect_equal(rows[[2]]$label, 'Run status')
    # no separate line of the analyte under the title
    expect_false(any(vapply(short, function(b) identical(b$type, 'line'), TRUE)))
    # without an analyte there is no row
    args$analyte <- ''
    expect_false('Analyte' %in% vapply(Filter(function(b) isTRUE(b$status), first('detailed'))[[1]]$items,
                                       `[[`, '', 'label'))
})

test_that('a value without an interval has dashes for its limits, explained in the legend', {
    table <- data.frame(well = c('A1', 'A2', 'A3', 'A4'), C.est = c(10, 600, 0, NA), C.low = c(8.5, NA, NA, NA),
                        C.up = c(12, NA, NA, NA), RS = c('OK', 'Above', 'OD <= blank', 'Missing OD'),
                        VS = c('Interp', 'Extrap', 'Subst', 'None'))
    coded <- LinearityApp:::report_codes(table, 'en')
    expect_equal(coded$data$C.low, c('8.5', '\u2013', '', ''))
    expect_equal(coded$data$C.up, c('12', '\u2013', '', ''))
    expect_match(LinearityApp:::report_legend(list(coded), 'en'), 'in C.low and C.up \u2013 no interval', fixed = TRUE)
    # the column stays aligned as numbers
    ft <- LinearityApp:::report_flextable(coded$data)
    expect_equal(unname(ft$body$styles$pars$text.align$data[1, 'C.low']), 'right')
    # every value with its interval: the numbers are left as they are
    expect_equal(LinearityApp:::report_codes(table[1, ], 'en')$data$C.low, 8.5)
})

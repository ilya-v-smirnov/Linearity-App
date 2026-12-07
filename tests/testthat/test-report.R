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
    blocks <- function(operator, plate, lang = 'en') {
        LinearityApp:::report_blocks('short', date = '2026-11-14', title = 'Test report', method = 'm',
                                     model_table = data.frame(), result_table = data.frame(),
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
         notes = c('note one'), lang = lang)
}

test_that('short and detailed reports have different sections', {
    args <- report_args()
    short <- do.call(LinearityApp:::report_blocks, c(list('short'), args))
    detailed <- do.call(LinearityApp:::report_blocks, c(list('detailed'), args))
    headings <- function(blocks) {
        vapply(Filter(function(b) b$type %in% c('heading', 'subheading'), blocks), `[[`, '', 'text')
    }
    expect_equal(headings(short), c('Standard curve', 'Result', 'Technical replicates', 'Agreement between sample dilutions'))
    expect_true(all(c('Analysis parameters', 'Standard curve', 'Comparison of models', 'Quality of the run',
                      'Standards (level means)', 'Dilution linearity', 'Result', 'Technical replicates', 'Warnings') %in% headings(detailed)))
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
    expect_identical(short[[i - 1]]$data, args$model_table)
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
    expect_false('Scale: ' %in% labels('short'))
    expect_true('Scale: ' %in% labels('detailed'))
    expect_true('Weighting: ' %in% labels('short'))
    args$weights <- NULL
    expect_false('Weighting: ' %in% labels('short'))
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
    expect_equal(vapply(params[[1]]$items, `[[`, '', 'label'), c('Calibration method: ', 'Weighting: '))
    # in Word: a table without lines, the values in bold
    path <- tempfile(fileext = '.docx')
    LinearityApp:::write_report(short, path, get_plots(calculate(load_sample('bca'), 'QRM')))
    text <- officer::docx_summary(officer::read_docx(path))
    expect_true(all(c('Calibration method: ', tr('model.QRM', 'en')) %in% text$text[text$content_type == 'table cell']))
    expect_true('Agreement between sample dilutions' %in% text$text)
})

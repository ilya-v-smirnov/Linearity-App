test_that('file names carry the date, the analyte and the content', {
    f <- LinearityApp:::export_filename
    expect_equal(f(as.Date('2026-03-05'), 'IL-6', 'report_short', 'pdf'), '2026-03-05_IL-6_report_short.pdf')
    expect_equal(f('2026-03-05', ' TNF alpha: free ', 'tables', 'xlsx'), '2026-03-05_TNF_alpha-_free_tables.xlsx')
    expect_equal(f('2026-03-05', '', 'summary', 'xlsx'), '2026-03-05_summary.xlsx')
    expect_equal(f('2026-03-05', NA, 'plot', 'jpeg'), '2026-03-05_plot.jpeg')
})

test_that('sheet names are those Excel accepts, unique and at most 31 characters long', {
    names <- LinearityApp:::excel_sheet_names(c('a[b]:c*d?e/f\\g', 'Problems found in the file:', 'Results', 'results',
                                                strrep('x', 40), strrep('x', 40)))
    expect_equal(names[1:3], c('abcdefg', 'Problems found in the file', 'Results'))
    expect_equal(names[4], 'results (2)')
    expect_true(all(nchar(names) <= 31))
    expect_equal(length(unique(tolower(names))), length(names))
})

test_that('a sheet without a table is kept only with the reason of its absence', {
    sheet <- LinearityApp:::table_sheet
    expect_null(sheet('Empty', NULL))
    expect_null(sheet('Empty', data.frame()))
    expect_equal(sheet('Planned', NULL, absent = 'No value')$absent, 'No value')
    expect_null(sheet('Table', data.frame(x = 1))$absent)
})

test_that('the workbook of all tables has filters and a frozen header on the result sheets only', {
    file <- tempfile(fileext = '.xlsx')
    sheets <- list(LinearityApp:::table_sheet('Coefficients', data.frame(coef = c('a', 'b'), est = c(1, 2))),
                   NULL,
                   LinearityApp:::table_sheet('Results', data.frame(well = c('A1', 'A2'), C = c(1.23456, 2)),
                                              filter = TRUE, formats = list(C = list(fun = 'signif', digits = 3))),
                   LinearityApp:::table_sheet('Quality controls (summary)', NULL, TRUE, absent = 'No result'))
    LinearityApp:::write_tables_xlsx(sheets, file)
    wb <- openxlsx::loadWorkbook(file)
    expect_equal(names(wb), c('Coefficients', 'Results', 'Quality controls (summary)'))
    filters <- vapply(wb$worksheets, function(w) length(w$autoFilter) > 0, TRUE)
    expect_equal(filters, c(FALSE, TRUE, FALSE))
    expect_match(paste(wb$worksheets[[2]]$sheetViews, collapse = ''), 'frozen', fixed = TRUE)
    # the values at full precision
    expect_equal(openxlsx::read.xlsx(file, 'Results')$C, c(1.23456, 2))
    expect_equal(openxlsx::read.xlsx(file, 3, colNames = FALSE)[1, 1], 'No result')

    # nothing to export: one sheet that says so
    LinearityApp:::write_tables_xlsx(list(), file, 'en')
    expect_length(openxlsx::getSheetNames(file), 1)
})

test_that('PDF columns share the text width without going under their longest word', {
    w <- LinearityApp:::pdf_column_widths
    expect_equal(w(c(1, 2), 7), c(1, 2))
    # a preferred fraction widens a narrow table
    expect_equal(sum(w(c(1, 2), 6, fraction = 1)), 6)
    # the wide columns share what the narrow ones leave
    out <- w(c(0.5, 0.5, 4, 6), 7)
    expect_equal(out[1:2], c(0.5, 0.5))
    expect_equal(sum(out), 7)
    expect_equal(out[3] / out[4], 4 / 6)
    # but none under its longest word
    out <- w(c(0.5, 3, 6), 4, least = c(0.5, 1.5, 0.5))
    expect_equal(out[2], 1.5)
    expect_equal(sum(out), 4)
})

test_that('a mark of acceptance and its reason stay on one line of a PDF table', {
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())
    fonts <- LinearityApp:::pdf_fonts()
    data <- data.frame(Sample = c('Treated 1', 'Treated 2'), Accepted = c('\u2713', '\u2717 CV, deviation'))
    rows <- LinearityApp:::pdf_table(list(data = data), 7, fonts)$rows
    # a wrapped cell would make its row about twice as high
    expect_lt(rows[2], 1.5 * rows[1])
})

test_that('the PDF layout keeps headings with what follows and splits tables by rows', {
    piece <- function(h, keep = FALSE) list(kind = 'piece', piece = list(height = h), keep = keep)
    table <- function(n) {
        list(kind = 'table', table = list(header = 0.5, rows = rep(0.5, n),
                                          make = function(from, to) list(height = 0.5 * (to - from + 2),
                                                                         rows = c(from, to))))
    }
    spans <- function(pages) {
        parts <- unlist(lapply(pages, function(p) Filter(function(x) !is.null(x$item$piece$rows), p)),
                        recursive = FALSE)
        do.call(rbind, lapply(parts, function(x) x$item$piece$rows))
    }
    pages <- LinearityApp:::pdf_layout(list(piece(7.5), piece(0.5, keep = TRUE), table(30)), height = 9)
    # the heading does not fit with the header and the first two rows: it goes to the next page with the table
    expect_length(pages[[1]], 1)
    expect_equal(pages[[2]][[1]]$item$piece$height, 0.5)
    s <- spans(pages)
    # every row once, in order, the header repeated on each page, never a single row on a page
    expect_equal(s[1, 1], 1)
    expect_equal(s[nrow(s), 2], 30)
    expect_true(all(s[-1, 1] == s[-nrow(s), 2] + 1))
    expect_true(all(s[, 2] - s[, 1] >= 1))
    # a short table that does not fit at the bottom goes whole to the next page
    pages <- LinearityApp:::pdf_layout(list(piece(6), table(8)), height = 9)
    expect_length(pages, 2)
    expect_equal(spans(pages), matrix(c(1, 8), 1))
    # a page break starts a new page
    expect_length(LinearityApp:::pdf_layout(list(piece(1), list(kind = 'break'), piece(1)), 9), 2)
})

test_that('the PDF is written by Quartz when Cairo cannot be loaded, and an error tells when there is neither', {
    # cairo_pdf() on macOS without XQuartz: a warning and no device
    no_cairo <- function(...) warning('failed to load cairo DLL')
    file <- tempfile(fileext = '.pdf')
    used <- NULL
    quartz <- function(type, file, width, height, family) {
        used <<- c(type, family)
        grDevices::pdf(file, width = width, height = height)
    }
    open <- length(grDevices::dev.list())
    expect_no_warning(LinearityApp:::open_pdf_device(file, 8, 11, 'Arial', cairo = no_cairo, quartz = quartz))
    expect_length(grDevices::dev.list(), open + 1)
    grDevices::dev.off()
    expect_equal(used, c('pdf', 'Arial'))
    expect_error(LinearityApp:::open_pdf_device(file, 8, 11, 'Arial', cairo = no_cairo, quartz = NULL),
                 'no PDF device', class = 'lin_error')
    expect_length(grDevices::dev.list(), open)
})

test_that('the PDF report is written from the blocks of the report, a long table over several pages', {
    r <- calculate(load_sample('griess'), 'LRM')
    long <- data.frame(Sample = paste('Sample', seq_len(120)), C = seq_len(120) / 7, Accepted = '✓')
    blocks <- list(list(type = 'page_header', items = list(list(label = 'Operator: ', value = 'A'))),
                   list(type = 'date', text = '05.03.2026'),
                   list(type = 'title', text = 'Line one\nLine two'),
                   list(type = 'line', label = 'Analyte: ', value = 'IL-6'),
                   list(type = 'params', items = list(list(label = 'Units: ', value = 'pg/ml'))),
                   list(type = 'plot', height = 3),
                   list(type = 'heading', text = 'Results'),
                   list(type = 'table', data = long, align = 'left'),
                   list(type = 'legend', text = 'C - concentration'),
                   list(type = 'list', items = c('first', 'second')))
    file <- tempfile(fileext = '.pdf')
    LinearityApp:::write_report_pdf(blocks, file, get_plots(r, plot.theme = report_theme()))
    # the pages themselves are checked by the layout (see above): here the file is a PDF
    expect_identical(readBin(file, 'raw', 4), charToRaw('%PDF'))
    expect_gt(file.size(file), 10000)
})

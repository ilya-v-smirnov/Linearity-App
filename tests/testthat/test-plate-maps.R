write_grid <- function(path, sheet, values) {
    wb <- openxlsx::loadWorkbook(path)
    openxlsx::writeData(wb, sheet, as.data.frame(values), startRow = 2, startCol = 2, colNames = FALSE)
    openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
}

filled_plate_maps <- function() {
    layout <- LinearityApp:::plate_layout_codes(96, 6, 2, 4)
    conc <- c(32, 16, 8, 4, 2, 1)
    path <- tempfile(fileext = '.xlsx')
    make_plate_maps(path, layout, conc)
    od <- matrix(NA, 8, 12)
    od[1:7, 1:2] <- c(0.1 * conc + 0.05, 0.05)
    od[1:4, 3] <- c('0,55', '1.05', '2.05', '0.3')
    write_grid(path, 'OD', od)
    name <- matrix(NA, 8, 12)
    name[1:4, 3] <- c('A', 'A', 'B', 'C')
    write_grid(path, 'sample.name', name)
    dil <- matrix(NA, 8, 12)
    dil[1:4, 3] <- c(1, 1, 2, 1)
    write_grid(path, 'dilution', dil)
    list(path = path, layout = layout, conc = conc)
}

test_that('plate maps template has a grid per column filled from the layout', {
    layout <- LinearityApp:::plate_layout_codes(96, 7, 2, 10, standards = 'after')
    conc <- 100 / 2^(0:6)
    path <- tempfile(fileext = '.xlsx')
    make_plate_maps(path, layout, conc)
    sheets <- readxl::excel_sheets(path)
    expect_equal(sheets, c('sample.name', 'sample.date', 'type', 'dilution', 'conc', 'OD'))
    type <- LinearityApp:::read_grid(path, 'type')
    expect_equal(unname(type[, 1]), rep('sample', 8))
    expect_equal(unname(type[, 3]), c(rep('standard', 7), 'wash buffer blank'))
    conc_grid <- LinearityApp:::read_grid(path, 'conc')
    expect_equal(as.numeric(conc_grid[1:7, 3]), conc)
    expect_true(is.na(conc_grid[8, 3]))
    expect_equal(unname(LinearityApp:::read_grid(path, 'sample.name')[, 1]), rep('X', 8))
    expect_true(is.na(LinearityApp:::read_grid(path, 'sample.name')[1, 3]))
    expect_equal(sum(LinearityApp:::read_grid(path, 'OD') == 'X', na.rm = TRUE), sum(!is.na(layout)))
    expect_true(LinearityApp:::is_plate_maps_workbook(path))
    expect_false(LinearityApp:::is_plate_maps_workbook(sample_path('bca_plate.xlsx')))
})

test_that('filled plate maps are read and calculated', {
    x <- filled_plate_maps()
    data <- check_assay(read_assay(x$path))
    expect_equal(data$well[1:3], c('A1', 'A2', 'A3'))
    expect_equal(sum(data$type == 'standard'), 12)
    expect_equal(sum(data$type == 'blank'), 2)
    expect_equal(data$OD[data$well == 'A3'], 0.55)
    expect_equal(data$conc[data$well == 'B1'], 16)
    r <- calculate(data, 'LRM', linear = TRUE)
    expect_equal(r$result$conc, c(5, 10, 40, 2.5), tolerance = 1e-8)
    expect_equal(r$result$sample.name, c('A', 'A', 'B', 'C'))
    # sample.date was not filled in: placeholders are reported and ignored
    problems <- problems_table(attr(data, 'problems'), 'en')
    expect_match(paste(problems[[3]], collapse = ' '), 'placeholder X', fixed = TRUE)
})

test_that('new sheets become columns; orphan values and bad numbers are reported', {
    x <- filled_plate_maps()
    wb <- openxlsx::loadWorkbook(x$path)
    openxlsx::cloneWorksheet(wb, 'Group', 'sample.name')
    openxlsx::saveWorkbook(wb, x$path, overwrite = TRUE)
    group <- matrix(NA, 8, 12)
    group[1:4, 3] <- c('ctrl', 'ctrl', 'trt', 'trt')
    group[1, 10] <- 'stray'
    write_grid(x$path, 'Group', group)
    od <- matrix(NA, 8, 12)
    od[1:7, 1:2] <- c(0.1 * x$conc + 0.05, 0.05)
    od[1:4, 3] <- c('0.55', 'n/a', '2.05', '0.3')
    write_grid(x$path, 'OD', od)

    data <- read_assay(x$path)
    expect_equal(data$Group[data$type == 'sample'], c('ctrl', 'ctrl', 'trt', 'trt'))
    expect_true(is.na(data$OD[data$well == 'B3']))
    problems <- paste(problems_table(attr(data, 'problems'), 'en')[[3]], collapse = ' ')
    expect_match(problems, 'without a type are ignored: A10', fixed = TRUE)
    expect_match(problems, "Non-numeric value 'n/a' on sheet OD", fixed = TRUE)
})

test_that('plate maps with grids of different sizes are rejected', {
    x <- filled_plate_maps()
    wb <- openxlsx::loadWorkbook(x$path)
    openxlsx::addWorksheet(wb, 'extra')
    openxlsx::writeData(wb, 'extra', t(as.character(1:6)), startCol = 2, startRow = 1, colNames = FALSE)
    openxlsx::writeData(wb, 'extra', LETTERS[1:4], startCol = 1, startRow = 2, colNames = FALSE)
    openxlsx::saveWorkbook(wb, x$path, overwrite = TRUE)
    expect_error(check_assay(read_assay(x$path)), 'differs in size')
})

test_that('long table template follows the layout', {
    layout <- LinearityApp:::plate_layout_codes(96, 5, 1, 3, by = 'row')
    long <- make_long_table(layout, conc = c(10, 5, 2.5, 1.25, 0.625), by = 'row')
    expect_equal(long$well[1:6], c('A1', 'A2', 'A3', 'A4', 'A5', 'A6'))
    expect_equal(long$type, c(rep('standard', 5), 'wash buffer blank', rep('sample', 3)))
    expect_equal(long$conc[1:5], c(10, 5, 2.5, 1.25, 0.625))
    expect_equal(long$dilution, c(rep(NA, 6), 1, 1, 1))
})

test_that('quality controls are written with their nominal concentrations and read back', {
    layout <- LinearityApp:::plate_layout_codes(96, 6, 2, 4)
    layout <- LinearityApp:::edit_layout(layout, c('A4', 'B4'), 'qc', qc_level = 1)
    layout <- LinearityApp:::edit_layout(layout, c('C4', 'D4'), 'qc', qc_level = 2)
    conc <- c(32, 16, 8, 4, 2, 1)

    long <- make_long_table(layout, conc, qc_conc = c(3, NA))
    qc <- long[long$type == 'QC', ]
    expect_equal(qc$well, c('A4', 'B4', 'C4', 'D4'))
    expect_equal(qc$conc, c(3, 3, NA, NA))
    expect_equal(qc$dilution, c(1, 1, 1, 1))

    path <- tempfile(fileext = '.xlsx')
    make_plate_maps(path, layout, conc, qc_conc = c(3, NA))
    expect_equal(unname(LinearityApp:::read_grid(path, 'type')[1:4, 4]), rep('QC', 4))
    expect_equal(unname(LinearityApp:::read_grid(path, 'conc')[1:4, 4]), c('3', '3', 'X', 'X'))

    # the user fills in the missing nominal concentration of QC2
    conc_grid <- matrix(suppressWarnings(as.numeric(LinearityApp:::read_grid(path, 'conc'))), nrow = 8)
    conc_grid[3:4, 4] <- 24
    write_grid(path, 'conc', conc_grid)
    od <- matrix(NA, 8, 12)
    od[1:7, 1:2] <- c(0.1 * conc + 0.05, 0.05)
    od[1:4, 3] <- c(0.55, 1.05, 2.05, 0.3)
    od[1:4, 4] <- c(0.35, 0.35, 2.45, 2.45)
    write_grid(path, 'OD', od)
    name <- matrix(NA, 8, 12)
    name[1:4, 3] <- c('A', 'A', 'B', 'C')
    write_grid(path, 'sample.name', name)
    dil <- matrix(NA, 8, 12)
    dil[1:4, 3] <- 1
    write_grid(path, 'dilution', dil)

    data <- check_assay(read_assay(path))
    expect_equal(LinearityApp:::data_counts(data)[['qc']], 2)
    r <- calculate(data, 'LRM', linear = TRUE)
    expect_equal(r$qc$nominal, c(3, 3, 24, 24))
    expect_equal(r$qc$recovery, c(100, 100, 100, 100))
})

sheet_formulas <- function(path, sheet = 1) {
    dir <- tempfile()
    utils::unzip(path, exdir = dir)
    xml <- paste(readLines(file.path(dir, 'xl', 'worksheets', paste0('sheet', sheet, '.xml')), warn = FALSE),
                 collapse = '')
    gsub('&quot;', '"', regmatches(xml, gregexpr('<f>[^<]*</f>', xml))[[1]], fixed = TRUE)
}

no_capture_layout <- function() {
    layout <- LinearityApp:::plate_layout_codes(96, 6, 1, 3, series_blank = 'Z')   # X1...X3 in A2:C2
    edit <- function(g, wells, action, level = 1) LinearityApp:::edit_layout(g, wells, action, qc_level = level)
    layout <- edit(layout, 'A4', 'ncc_sample', 2)
    layout <- edit(layout, 'B4', 'ncc_standard', 3)
    layout <- edit(layout, 'C4', 'ncc_wash')
    layout <- edit(layout, 'D4', 'blank_sample')
    edit(layout, 'E4', 'chromogen_blank')
}

test_that('the templates name the new well types and link a no-capture control to its sample', {
    layout <- no_capture_layout()
    conc <- c(32, 16, 8, 4, 2, 1)
    long <- make_long_table(layout, conc)
    expect_equal(long$type[long$well %in% c('G1', 'A4', 'B4', 'C4', 'D4', 'E4')],
                 c('zero', 'no-capture sample', 'no-capture calibrator', 'no-capture wash', 'blank sample',
                   'chromogen blank'))
    expect_equal(long$conc[long$well == 'B4'], 8)
    expect_equal(long$dilution[long$well == 'A4'], 1)
    links <- attr(long, 'links')
    expect_equal(long$well[links[long$well == 'A4']], 'B2')
    expect_true(all(is.na(links[long$well != 'A4'])))
    # the name, date and dilution of the control repeat those of its sample (row of B2 + 1 for the header)
    path <- tempfile(fileext = '.xlsx')
    LinearityApp:::write_long_table(long, path)
    row <- which(long$well == 'B2') + 1
    expect_equal(sheet_formulas(path), sprintf('<f>IF(%s%d="","",%s%d)</f>', c('B', 'C', 'E'), row,
                                               c('B', 'C', 'E'), row))
    # read back: the names of the templates are the types of the data
    back <- normalize_table(read_table(path))
    expect_equal(back$type[back$well %in% c('G1', 'A4', 'B4', 'C4', 'D4', 'E4')],
                 c('zero', 'ncc_sample', 'ncc_standard', 'ncc_wash', 'blank_sample', 'chromogen_blank'))

    path <- tempfile(fileext = '.xlsx')
    make_plate_maps(path, layout, conc)
    type <- LinearityApp:::read_grid(path, 'type')
    expect_equal(unname(type[1:5, 4]), c('no-capture sample', 'no-capture calibrator', 'no-capture wash',
                                         'blank sample', 'chromogen blank'))
    expect_equal(type[['G', 1]], 'zero')
    expect_equal(as.numeric(LinearityApp:::read_grid(path, 'conc')[['B', 4]]), 8)
    # sample.name, sample.date and dilution: A4 repeats B2 (column 2 of the plate is column C of the sheet)
    for (sheet in c(1, 2, 4)) expect_equal(sheet_formulas(path, sheet), '<f>IF(C3="","",C3)</f>')
})

test_that('the long table accepts the names of the types in any form', {
    tab <- data.frame(type = c(rep('standard', 5), 'Wash buffer blank', 'Reagent blank', 'Chromogen blank',
                               'Blank sample', 'Zero calibrator', 'No-capture wash', 'No-capture sample',
                               'no-capture calibrator', 'sample'),
                      conc = c(1, 2, 4, 8, 16, NA, NA, NA, NA, NA, NA, NA, 4, NA),
                      sample.name = c(rep(NA, 11), 'A', NA, 'A'),
                      dilution = c(rep(NA, 11), 1, NA, 1),
                      OD = c(0.1, 0.2, 0.4, 0.8, 1.6, 0, 0, 0.01, 0.02, 0.01, 0.03, 0.05, 0.06, 0.5))
    data <- check_assay(normalize_table(tab))
    expect_equal(data$type[6:13], c('blank', 'blank', 'chromogen_blank', 'blank_sample', 'zero', 'ncc_wash',
                                    'ncc_sample', 'ncc_standard'))
    expect_length(attr(data, 'problems'), 0)
    # a control that names no sample or no level of the plate is reported
    tab$sample.name[12] <- 'B'
    tab$conc[13] <- 3
    problems <- problems_table(attr(check_assay(normalize_table(tab)), 'problems'), 'en')
    expect_match(paste(problems[[3]], collapse = ' '), 'no sample with the same name and dilution', fixed = TRUE)
    expect_match(paste(problems[[3]], collapse = ' '), 'matches no standard level', fixed = TRUE)
})

test_that('the blank sample and the chromogen blank are subtracted only when chosen', {
    data <- synthetic_data(function(x) 0.1 * x)
    data$type[data$type == 'blank'] <- c('blank_sample', 'chromogen_blank')
    r <- calculate(data, 'LIN')
    expect_equal(r$background$status, 'none')
    expect_match(message_text(r$notes), 'only when chosen', fixed = TRUE, all = FALSE)
    expect_equal(calculate(data, 'LIN', background = 'chromogen_blank')$nc_value, 0.05)
    ui <- as.character(LinearityApp:::background_import_ui(data, 'en'))
    expect_match(ui, 'No background is subtracted by default', fixed = TRUE)
    expect_match(ui, '(Chromogen blank (1 well(s)), Blank sample (1 well(s)))', fixed = TRUE)

    data$type[nrow(data) - 1] <- 'ncc_wash'
    data <- rbind(data, transform(data[nrow(data), ], type = 'blank'))
    expect_match(as.character(LinearityApp:::background_import_ui(data, 'en')),
                 'No-capture controls (No capture + buffer (1 well(s))) are recognised', fixed = TRUE)
})

# Plate maps workbook (one grid per variable) and long table templates built from a layout.
# Key: make_long_table(), make_plate_maps(), is_plate_maps_workbook(), read_plate_maps().

#' Plate Maps Format
#'
#' A workbook with one plate grid (rows A, B, ...; columns 1, 2, ...) per
#' column of the data set. The sheet name is the column name: `type`, `conc`,
#' `sample.name`, `sample.date`, `dilution`, `OD` or any other name, which
#' becomes an additional column. The `type` sheet is required: every well with
#' a type is a row of the data set (`standard`, `chromogen blank`, `wash buffer
#' blank`, `blank sample`, `zero`, `no-capture wash`, `no-capture sample`,
#' `no-capture calibrator`, `QC`, `sample`; see [type_names()] and
#' [normalize_table()]). A no-capture control with a sample takes the name,
#' date and dilution of its sample (formulas in the template); one with a
#' calibrator the concentration of its level. Cells that still contain the
#' placeholder `X` are treated as empty. Sheets without a grid are ignored.
#'
#' The template is written by [make_plate_maps()] and read by [read_assay()].
#'
#' @name plate_maps_format
NULL


#' Columns of a Data Set Prepared from a Layout
#'
#' @param layout Character matrix of well codes (see [plate_layout_codes()]).
#' @param conc Concentrations of the standard levels (`S1`, `S2`, ...).
#' @param by Filling direction: order of the rows of the result.
#' @param qc_conc Nominal concentrations of the quality controls (`QC1`,
#'   `QC2`, ...); missing values stay empty.
#'
#' @return A data.frame with `well`, `code`, `type`, `conc` and `target`
#'   (the row of the sample of a no-capture control with a sample, `NA`
#'   otherwise), one row per used well.
#' @keywords internal
layout_wells <- function(layout, conc, by = 'column', qc_conc = numeric(0)) {
    order <- fill_order(layout, by)
    order <- order[!is.na(layout[order])]
    well_names <- outer(rownames(layout), colnames(layout), paste0)
    code <- layout[order]
    type <- classify_codes(code)
    std_code <- sub('^NCC-', '', code)
    level <- suppressWarnings(as.integer(sub('^S', '', std_code)))
    target <- ifelse(type %in% 'ncc_sample', match(sub('^NCC-', '', code), code), NA_integer_)
    data.frame(well = well_names[order], code = code, type = type,
               conc = ifelse(type %in% c('standard', 'ncc_standard'), conc[level], qc_nominal(code, qc_conc)),
               target = target)
}


#' Excel Formula Repeating a Cell Unless It Is Empty
#' @keywords internal
link_formula <- function(col, row) {
    cell <- paste0(openxlsx::int2col(col), row)
    sprintf('IF(%s="","",%s)', cell, cell)
}


#' Long Table Template from a Plate Layout
#'
#' @inheritParams layout_wells
#'
#' @return A data.frame with one row per used well: `well`, `sample.name`,
#'   `sample.date`, `type` (see [type_names()]), `dilution` (1 for samples,
#'   quality controls and no-capture controls with a sample), `conc`
#'   (standards, quality controls and no-capture controls with a calibrator)
#'   and `OD` (empty). The attribute `links` gives, for each row, the row of
#'   the sample of a no-capture control with a sample (see
#'   [write_long_table()]).
#' @export
#' @examples
#' layout <- LinearityApp:::plate_layout_codes(96, n.levels = 7, n.standard = 2, n.sample = 10)
#' head(make_long_table(layout, conc = 100 / 2^(0:6)))
make_long_table <- function(layout, conc, by = 'column', qc_conc = numeric(0)) {
    w <- layout_wells(layout, conc, by, qc_conc)
    out <- data.frame(well = w$well,
                      sample.name = NA_character_,
                      sample.date = NA_character_,
                      type = type_names(w$type),
                      dilution = ifelse(w$type %in% c('sample', 'QC', 'ncc_sample'), 1, NA_real_),
                      conc = w$conc,
                      OD = NA_real_)
    attr(out, 'links') <- w$target
    out
}


#' Write a Long Table Template
#'
#' Writes [make_long_table()] to an Excel workbook; the name, date and
#' dilution of a no-capture control with a sample are formulas repeating
#' those of its sample, so they are filled in once.
#'
#' @param table Output of [make_long_table()].
#' @param file Output `.xlsx` path.
#'
#' @return The path, invisibly.
#' @keywords internal
write_long_table <- function(table, file) {
    links <- attr(table, 'links')
    wb <- openxlsx::buildWorkbook(table)
    sheet <- 1
    for (i in which(!is.na(links))) {
        for (column in c('sample.name', 'sample.date', 'dilution')) {
            col <- match(column, names(table))
            openxlsx::writeFormula(wb, sheet, link_formula(col, links[i] + 1), startCol = col, startRow = i + 1)
        }
    }
    openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    invisible(file)
}


#' Write a Plate Maps Template
#'
#' Writes a workbook in the [plate_maps_format]: the `type` and `conc` sheets
#' are filled from the layout, the cells to fill in on the `sample.name`,
#' `sample.date`, `dilution` and `OD` sheets (and on the `conc` sheet for
#' quality controls without a nominal concentration) are marked with `X`.
#'
#' @param file Output `.xlsx` path.
#' @param layout Character matrix of well codes (see [plate_layout_codes()]).
#' @param conc Concentrations of the standard levels (`S1`, `S2`, ...).
#' @param qc_conc Nominal concentrations of the quality controls (`QC1`,
#'   `QC2`, ...).
#'
#' @return The path, invisibly.
#' @export
#' @examples
#' layout <- LinearityApp:::plate_layout_codes(96, n.levels = 7, n.standard = 2, n.sample = 10)
#' path <- tempfile(fileext = '.xlsx')
#' make_plate_maps(path, layout, conc = 100 / 2^(0:6))
make_plate_maps <- function(file, layout, conc, qc_conc = numeric(0)) {
    used <- !is.na(layout)
    type <- matrix(classify_codes(layout), nrow = nrow(layout))
    level <- suppressWarnings(as.integer(sub('^S', '', sub('^NCC-', '', layout))))
    conc_grid <- matrix(ifelse(type %in% c('standard', 'ncc_standard'), conc[level], qc_nominal(layout, qc_conc)),
                        nrow = nrow(layout))
    qc_todo <- !is.na(type) & type == 'QC' & is.na(conc_grid)
    mark <- function(where) matrix(ifelse(where, 'X', NA_character_), nrow = nrow(layout))
    is_sample <- !is.na(type) & type == 'sample'
    # A no-capture control with a sample repeats the cell of its sample
    is_link <- which(!is.na(type) & type == 'ncc_sample')
    link_to <- match(sub('^NCC-', '', layout[is_link]), layout)

    wb <- openxlsx::createWorkbook()
    header <- openxlsx::createStyle(textDecoration = 'bold', halign = 'center',
                                    fgFill = '#DDEBF7', border = 'TopBottomLeftRight')
    cell <- openxlsx::createStyle(halign = 'center', border = 'TopBottomLeftRight')
    fills <- c(standard = '#CFE2F3', blank = '#E3E3E3', chromogen_blank = '#CCCCCC', blank_sample = '#DDD5C7',
               zero = '#D0E0E3', NC = '#EAD1DC', ncc_wash = '#E6B8AF', ncc_sample = '#FFE599',
               ncc_standard = '#F9CB9C', QC = '#FCE5CD', sample = '#D9EAD3', todo = '#FFF2CC')

    add_grid <- function(sheet, values, colour) {
        openxlsx::addWorksheet(wb, sheet)
        openxlsx::writeData(wb, sheet, t(colnames(layout)), startCol = 2, startRow = 1, colNames = FALSE)
        openxlsx::writeData(wb, sheet, rownames(layout), startCol = 1, startRow = 2, colNames = FALSE)
        openxlsx::writeData(wb, sheet, as.data.frame(values), startCol = 2, startRow = 2, colNames = FALSE)
        openxlsx::addStyle(wb, sheet, header, rows = 1, cols = seq_len(ncol(layout) + 1))
        openxlsx::addStyle(wb, sheet, header, rows = seq_len(nrow(layout)) + 1, cols = 1)
        openxlsx::addStyle(wb, sheet, cell, rows = seq_len(nrow(layout)) + 1,
                           cols = seq_len(ncol(layout)) + 1, gridExpand = TRUE)
        for (k in unique(colour[!is.na(colour)])) {
            idx <- which(!is.na(colour) & colour == k, arr.ind = TRUE)
            openxlsx::addStyle(wb, sheet, openxlsx::createStyle(fgFill = fills[[k]], halign = 'center',
                                                                border = 'TopBottomLeftRight'),
                               rows = idx[, 1] + 1, cols = idx[, 2] + 1, gridExpand = FALSE)
        }
        openxlsx::setColWidths(wb, sheet, cols = seq_len(ncol(layout) + 1), widths = 10)
    }
    todo <- function(where) matrix(ifelse(where, 'todo', NA_character_), nrow = nrow(layout))
    linked <- function(sheet) {
        for (j in seq_along(is_link)) {
            k <- is_link[j]
            target <- link_to[j]
            if (is.na(target)) next
            openxlsx::writeFormula(wb, sheet, link_formula((target - 1) %/% nrow(layout) + 2,
                                                           (target - 1) %% nrow(layout) + 2),
                                   startCol = (k - 1) %/% nrow(layout) + 2, startRow = (k - 1) %% nrow(layout) + 2)
        }
    }
    sample_colour <- ifelse(is_sample, 'todo', ifelse(!is.na(type) & type == 'ncc_sample', 'ncc_sample', NA))

    add_grid('sample.name', mark(is_sample), sample_colour)
    linked('sample.name')
    add_grid('sample.date', mark(is_sample), sample_colour)
    linked('sample.date')
    add_grid('type', matrix(ifelse(is.na(type), NA_character_, type_names(type)), nrow = nrow(layout)), type)
    add_grid('dilution', mark(is_sample), sample_colour)
    linked('dilution')
    add_grid('conc', conc_grid, ifelse(qc_todo, 'todo', type))
    for (k in which(qc_todo)) {
        openxlsx::writeData(wb, 'conc', 'X', startRow = (k - 1) %% nrow(layout) + 2,
                            startCol = (k - 1) %/% nrow(layout) + 2, colNames = FALSE)
    }
    add_grid('OD', mark(used), todo(used))
    openxlsx::activeSheet(wb) <- 1

    openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    invisible(file)
}


#' Is the File a Plate Maps Workbook?
#'
#' @param path File path.
#'
#' @return `TRUE` for an `.xlsx` file with a sheet named `type`.
#' @keywords internal
is_plate_maps_workbook <- function(path) {
    tolower(tools::file_ext(path)) == 'xlsx' && 'type' %in% tolower(trimws(readxl::excel_sheets(path)))
}


#' Read a Plate Maps Workbook
#'
#' See [plate_maps_format].
#'
#' @param path File path.
#'
#' @return A data.frame with one row per well with a type, columns `well`,
#'   `type` and one column per sheet with a grid, and an attribute `problems`.
#' @export
read_plate_maps <- function(path) {
    sheets <- readxl::excel_sheets(path)
    columns <- trimws(sheets)
    known <- c('sample.name', 'sample.date', 'type', 'dilution', 'conc', 'OD')
    canonical <- known[match(tolower(columns), tolower(known))]
    columns[!is.na(canonical)] <- canonical[!is.na(canonical)]

    type_sheet <- sheets[columns == 'type'][1]
    type <- read_grid(path, type_sheet)
    well_names <- outer(rownames(type), colnames(type), paste0)
    problems <- empty_problems()

    grids <- list()
    for (i in seq_along(sheets)) {
        if (columns[i] == 'type' || columns[i] %in% names(grids)) next
        grid <- tryCatch(read_grid(path, sheets[i]), error = function(e) NULL)
        if (is.null(grid)) next
        if (!identical(dim(grid), dim(type))) {
            problems <- add_problem(problems, 'error', loc_sheet(sheets[i]), 'error.maps_size_mismatch',
                                    size = paste(dim(grid), collapse = 'x'),
                                    type = paste(dim(type), collapse = 'x'))
            next
        }
        placeholder <- !is.na(grid) & toupper(grid) == 'X'
        if (any(placeholder & !is.na(type))) {
            problems <- add_problem(problems, 'warning', loc_sheet(sheets[i]), 'warning.placeholder_left',
                                    n = sum(placeholder & !is.na(type)))
        }
        grid[placeholder] <- NA
        orphan <- !is.na(grid) & is.na(type)
        if (any(orphan)) {
            problems <- add_problem(problems, 'warning', loc_sheet(sheets[i]), 'warning.values_without_type',
                                    wells = well_names[orphan])
        }
        grids[[columns[i]]] <- grid
    }

    used <- which(!is.na(type))
    rows <- (used - 1) %% nrow(type) + 1
    cols <- (used - 1) %/% nrow(type) + 1
    used <- used[order(rows, cols)]
    out <- data.frame(well = well_names[used], type = type[used])

    for (col in names(grids)) {
        values <- grids[[col]][used]
        if (col %in% c('OD', 'conc', 'dilution')) {
            number <- suppressWarnings(as.numeric(sub(',', '.', values, fixed = TRUE)))
            for (j in which(!is.na(values) & is.na(number))) {
                problems <- add_problem(problems, 'warning', loc_well(out$well[j]),
                                        'warning.value_not_numeric', sheet = col, value = values[j])
            }
            values <- number
        } else if (col == 'sample.date') {
            serial <- suppressWarnings(as.numeric(values))
            is_serial <- !is.na(serial)
            values[is_serial] <- format(as.Date(serial[is_serial], origin = '1899-12-30'), '%d.%m.%Y')
        } else {
            values <- utils::type.convert(values, as.is = TRUE)
        }
        out[[col]] <- values
    }

    out <- normalize_table(out)
    attr(out, 'problems') <- problems
    out
}

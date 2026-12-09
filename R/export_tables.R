# Workbook of all tables of the app: one sheet per table with Excel-safe names and number formats.
# Key: table_sheet(), write_tables_xlsx(). Each module returns its sheets; collected in mod_report.R.

#' A Sheet of the Workbook of All Tables
#'
#' @param name Name of the table in the app, the name of the sheet.
#' @param data A data.frame, or `NULL` when the table is expected by the
#'   design but has no result (see `absent`).
#' @param filter Whether the sheet gets the filters of Excel and a frozen
#'   header (the results and their analysis).
#' @param formats Number formats of the columns (see [value_formats()]), or
#'   `NULL`.
#' @param absent Why a table expected by the design has no result: written on
#'   the sheet in place of the table.
#'
#' @return A list, or `NULL` when there is neither a table nor a reason.
#' @keywords internal
table_sheet <- function(name, data, filter = FALSE, formats = NULL, absent = NULL) {
    has_rows <- is.data.frame(data) && nrow(data) > 0 && ncol(data) > 0
    if (!has_rows && is.null(absent)) return(NULL)
    list(name = name, data = if (has_rows) data, filter = filter, formats = formats,
         absent = if (!has_rows) absent)
}


#' Names of Sheets Excel Accepts
#'
#' The characters `[]:*?/\` are left out, a name is cut to 31 characters and
#' a repeated name gets a number.
#'
#' @param x Names of the tables.
#'
#' @return The names of the sheets.
#' @keywords internal
excel_sheet_names <- function(x) {
    x <- trimws(gsub('[\\[\\]:*?/\\\\]', '', x, perl = TRUE))
    x <- sub(':$', '', x)
    x[!nzchar(x)] <- 'Sheet'
    x <- substr(x, 1, 31)
    for (i in seq_along(x)) {
        k <- 1
        base <- x[i]
        while (tolower(x[i]) %in% tolower(x[seq_len(i - 1)])) {
            k <- k + 1
            suffix <- paste0(' (', k, ')')
            x[i] <- paste0(substr(base, 1, 31 - nchar(suffix)), suffix)
        }
    }
    x
}


#' Number Formats of a Table in a Workbook
#'
#' The cells keep the values at full precision and show them with the
#' number formats of [excel_formats()].
#'
#' @param wb A workbook.
#' @param sheet Name of the sheet.
#' @param table The table written from the first row (header) of the sheet.
#' @param formats Formats of the columns (see [value_formats()]).
#'
#' @return Called for its side effect on `wb`.
#' @keywords internal
add_number_formats <- function(wb, sheet, table, formats) {
    for (col in intersect(names(formats), names(table))) {
        f <- formats[[col]]
        codes <- excel_formats(table[[col]], f$fun, f$digits)
        for (code in unique(stats::na.omit(codes))) {
            openxlsx::addStyle(wb, sheet, openxlsx::createStyle(numFmt = code),
                               rows = which(codes == code) + 1, cols = match(col, names(table)), stack = TRUE)
        }
    }
}


#' Write All the Tables to a Workbook
#'
#' One table on each sheet, named as in the app (see [excel_sheet_names()]), the
#' header in bold. The sheets of the results and of their analysis get the
#' filters of Excel and a frozen header; a table expected by the design
#' without a result says why on its sheet.
#'
#' @param sheets List of sheets (see [table_sheet()]); `NULL` elements are
#'   left out.
#' @param file Path of the workbook.
#' @param lang Language code (the name of an empty workbook).
#'
#' @return `file`, invisibly.
#' @keywords internal
write_tables_xlsx <- function(sheets, file, lang = 'en') {
    sheets <- Filter(Negate(is.null), sheets)
    wb <- openxlsx::createWorkbook()
    header <- openxlsx::createStyle(textDecoration = 'bold', border = 'Bottom')
    if (length(sheets) == 0) {
        openxlsx::addWorksheet(wb, excel_sheet_names(tr('tab.results', lang)))
        openxlsx::writeData(wb, 1, tr('export.no_tables', lang))
    }
    names <- excel_sheet_names(vapply(sheets, `[[`, '', 'name'))
    for (k in seq_along(sheets)) {
        s <- sheets[[k]]
        name <- names[k]
        openxlsx::addWorksheet(wb, name)
        if (is.null(s$data)) {
            openxlsx::writeData(wb, name, s$absent)
            next
        }
        table <- s$data
        openxlsx::writeData(wb, name, table, headerStyle = header, withFilter = isTRUE(s$filter))
        if (isTRUE(s$filter)) openxlsx::freezePane(wb, name, firstRow = TRUE)
        if (!is.null(s$formats)) add_number_formats(wb, name, table, s$formats)
        openxlsx::setColWidths(wb, name, cols = seq_along(table), widths = 'auto')
    }
    openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    invisible(file)
}

#' Aggregate Results by Grouping Parameters
#'
#' @param result Result table from [calculate()].
#' @param group_vars Character vector of grouping columns.
#' @param round_fun,round_par Rounding of the aggregated statistics.
#'
#' @return A data.frame with `n` (all wells), `n.quantified` (wells with a
#'   value within the accepted range), `mean`, `sd`, `cv` (%), `min` and `max`
#'   of the wells used in the sample result (column `included` when present);
#'   `NULL` if no grouping columns are given.
#' @export
aggregate_result <- function(result, group_vars = 'sample.name',
                             round_fun = signif, round_par = 3) {
    if (length(group_vars) == 0) return(NULL)

    stat_or_na <- function(f, x) if (all(is.na(x))) NA_real_ else f(x, na.rm = TRUE)
    result$.used <- if ('included' %in% names(result)) ifelse(result$included, result$conc, NA_real_) else result$conc

    result |>
        group_by(across(all_of(group_vars))) |>
        summarise(n = n(),
                  n.quantified = sum(!is.na(.data$conc)),
                  mean = stat_or_na(base::mean, .data$.used),
                  sd = if (sum(!is.na(.data$.used)) >= 2) stats::sd(.data$.used, na.rm = TRUE) else NA_real_,
                  cv = cv_percent(.data$.used),
                  min = stat_or_na(base::min, .data$.used),
                  max = stat_or_na(base::max, .data$.used),
                  .groups = 'drop') |>
        mutate(across(all_of(c('mean', 'sd', 'min', 'max')), ~ round_fun(.x, round_par)),
               cv = round(.data$cv, 1)) |>
        as.data.frame()
}


#' Round a Result Table for the Report
#'
#' [calculate()] keeps the optical densities and the concentrations at full
#' precision, on which the quality controls and the samples are assessed. The
#' report shows its tables as text: they are rounded here, as the interactive
#' tables and the workbooks show them (see [value_formats()]), so that the
#' rounding cannot change a status.
#'
#' @param result Result or QC table from [calculate()].
#' @param round_fun,round_par Rounding of the concentrations (`conc`,
#'   `conc.est`, `conc.lower`, `conc.upper`); the optical densities (`OD`,
#'   `OD.corrected`) keep [od_digits()] significant digits and the recovery of
#'   the quality controls 0.1 %.
#' @param bias_limit Allowed bias (%) of each quality control, in the order
#'   of the rows (`bias.limit` of the wells of [assess_qc()]): a recovery that
#'   would read as 100 % +- the limit while it is not gets more decimals (see
#'   [limit_digits()]).
#'
#' @return The table with rounded values; `NULL` for `NULL`.
#' @export
round_result <- function(result, round_fun = signif, round_par = 3, bias_limit = NULL) {
    if (is.null(result)) return(NULL)
    for (col in intersect(c('OD', 'OD.corrected'), names(result))) {
        result[[col]] <- signif(result[[col]], od_digits())
    }
    for (col in intersect(c('conc', 'conc.est', 'conc.lower', 'conc.upper'), names(result))) {
        result[[col]] <- round_fun(result[[col]], round_par)
    }
    if ('recovery' %in% names(result)) {
        result$recovery <- round(result$recovery, recovery_digits(result$recovery, bias_limit))
    }
    result
}


#' Significant Digits of the Optical Densities Shown
#'
#' @return An integer: 4.
#' @keywords internal
od_digits <- function() 4L


#' Decimals of the Recoveries Shown
#'
#' @param recovery Recoveries (%) of the quality controls.
#' @param bias_limit Allowed bias (%) of each, or `NULL`.
#'
#' @return Integer vector: one decimal, more for a recovery that would read
#'   as 100 % +- the limit while it is not (see [limit_digits()]).
#' @keywords internal
recovery_digits <- function(recovery, bias_limit = NULL) {
    if (is.null(bias_limit)) return(rep(1L, length(recovery)))
    limit_digits(recovery, bias_limit, center = 100)
}


#' Display Formats of the Result Tables
#'
#' The tables keep the values at full precision; only what they show is
#' rounded: the optical densities to [od_digits()] significant digits, the
#' concentrations as chosen by the user, the recoveries to the decimals of
#' [recovery_digits()]. The interactive tables apply the formats when they
#' display a cell (see [results_datatable()]), the workbooks as the number
#' format of each cell (see [excel_formats()]), so that sorting, filtering and
#' a later import work on the exact values.
#'
#' @param table Result or QC table with the full column names (see
#'   [calculate()]); the decimals of the recoveries in column `.digits` when
#'   they depend on the limits (see [recovery_digits()]).
#' @param round_fun,round_par Rounding of the concentrations chosen by the user
#'   (see [mod_rounding]).
#'
#' @return A list named by column: `fun` (`"signif"` or `"round"`) and
#'   `digits` (one value, or one per row).
#' @keywords internal
value_formats <- function(table, round_fun = signif, round_par = 3) {
    fun <- if (identical(round_fun, round)) 'round' else 'signif'
    out <- list()
    for (col in intersect(c('OD', 'OD.corrected'), names(table))) {
        out[[col]] <- list(fun = 'signif', digits = od_digits())
    }
    for (col in intersect(c('conc', 'conc.est', 'conc.lower', 'conc.upper'), names(table))) {
        out[[col]] <- list(fun = fun, digits = round_par)
    }
    if ('recovery' %in% names(table)) {
        digits <- if ('.digits' %in% names(table)) table$.digits else recovery_digits(table$recovery)
        out$recovery <- list(fun = 'round', digits = as.integer(digits))
    }
    out
}


#' Decimals Shown for a Number of Significant Digits
#'
#' @param x Numeric vector, already rounded to the significant digits.
#' @param digits Significant digits.
#'
#' @return Integer vector: the decimals that show the significant digits,
#'   trailing zeros included (`0.1000` for four); 0 for numbers with more
#'   integer digits.
#' @keywords internal
signif_decimals <- function(x, digits) {
    digits <- rep_len(as.integer(digits), length(x))
    a <- abs(x)
    # Zero shows its significant digits as decimals (0.000 for four)
    a[!is.finite(a) | a == 0] <- 1
    # The tolerance keeps the exact powers of ten (log10(0.001) may land just below -3)
    pmax(0L, as.integer(digits - 1 - floor(log10(a) + 1e-9)))
}


#' Number Formats of the Cells of a Workbook
#'
#' The number format of each cell shows the value rounded while the cell keeps
#' it at full precision (see [value_formats()]). Excel has no format of
#' significant digits: each cell gets the decimals that show them
#' ([signif_decimals()]); values below 1e-4 or from 1e5 in absolute value are
#' shown in e-notation, as in the interactive tables. Excel cannot show fewer
#' digits than the integer part has: a number with more integer digits than
#' the significant digits, or rounded to tens or more, is shown as an integer.
#'
#' @param x Numeric vector.
#' @param fun `"signif"` or `"round"`.
#' @param digits Significant digits or decimals: one value, or one per value.
#'
#' @return Character vector of Excel number formats; `NA` for missing values.
#' @keywords internal
excel_formats <- function(x, fun, digits) {
    digits <- rep_len(as.integer(digits), length(x))
    zeros <- function(d) ifelse(d > 0, paste0('0.', strrep('0', pmax(d, 0))), '0')
    out <- rep(NA_character_, length(x))
    ok <- is.finite(x)
    if (!any(ok)) return(out)
    if (fun == 'round') {
        out[ok] <- zeros(digits[ok])
        return(out)
    }
    v <- signif(x[ok], digits[ok])
    a <- abs(v)
    sci <- a != 0 & (a < 1e-4 | a >= 1e5)
    out[ok] <- ifelse(sci, paste0(zeros(digits[ok] - 1), 'E+00'), zeros(signif_decimals(v, digits[ok])))
    out
}


#' Write Result Tables to a Workbook
#'
#' Each table on a sheet of its own; the cells keep the values at full
#' precision and show them with the number formats of [excel_formats()].
#'
#' @param sheets Named list of data.frames.
#' @param formats List of the formats of each sheet (see [value_formats()]),
#'   named by sheet and, within, by the column names of the table; sheets
#'   without formats are written as they are.
#' @param file Path of the workbook.
#'
#' @return `file`, invisibly.
#' @keywords internal
write_result_xlsx <- function(sheets, formats, file) {
    wb <- openxlsx::createWorkbook()
    for (sheet in names(sheets)) {
        table <- sheets[[sheet]]
        openxlsx::addWorksheet(wb, sheet)
        openxlsx::writeData(wb, sheet, table)
        for (col in intersect(names(formats[[sheet]]), names(table))) {
            f <- formats[[sheet]][[col]]
            codes <- excel_formats(table[[col]], f$fun, f$digits)
            for (code in unique(stats::na.omit(codes))) {
                openxlsx::addStyle(wb, sheet, openxlsx::createStyle(numFmt = code),
                                   rows = which(codes == code) + 1, cols = match(col, names(table)), stack = TRUE)
            }
        }
    }
    openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    invisible(file)
}


#' Translate the Status Columns of a Result Table
#'
#' @param result Result table from [calculate()].
#' @param lang Language code.
#'
#' @return The table with translated `flag` and `included`, the short labels
#'   of `value.source` (see [value_source_labels()]), and without
#'   `OD.le.blank`: a signal at or below the background reads from
#'   `OD.corrected`.
#' @export
localize_result <- function(result, lang = 'en') {
    if (is.null(result)) return(NULL)
    if ('flag' %in% names(result)) {
        result$flag <- translate_flags(result$flag, lang)
    }
    if ('value.source' %in% names(result)) {
        result$value.source <- unname(value_source_labels()[result$value.source])
    }
    if ('included' %in% names(result)) {
        result$included <- ifelse(result$included %in% TRUE, tr('value.inc_yes', lang), tr('value.inc_no', lang))
    }
    result$OD.le.blank <- NULL
    result
}


#' Short Column Names of the Result Tables
#'
#' Syntactically valid in R, so that an exported table keeps its headers when
#' it is imported (see [make.names()]), and the same in every language.
#'
#' @return A named character vector: the short name of each column.
#' @keywords internal
column_abbreviations <- function() {
    c(sample.name = 'sample', sample.date = 'date', dilution = 'DF', OD.corrected = 'OD.net', conc = 'C',
      conc.est = 'C.est', conc.lower = 'C.low', conc.upper = 'C.up', flag = 'RS', value.source = 'VS',
      included = 'Inc', nominal = 'Nom', recovery = 'Rec')
}


#' Short Names of Columns
#'
#' The data may have additional columns of the user with any name. A column
#' whose short name is already taken by such a column keeps its full name, so
#' that the headers of a table stay unique.
#'
#' @param columns Column names of one table.
#'
#' @return Character vector of the names to show.
#' @keywords internal
short_columns <- function(columns) {
    short <- column_abbreviations()
    known <- columns %in% names(short)
    out <- columns
    out[known] <- unname(short[columns[known]])
    taken <- known & out %in% columns[!known]
    out[taken] <- columns[taken]
    out
}


#' Shorten the Column Names of a Table
#'
#' @param table A table with the column names of [calculate()].
#'
#' @return The table with the names of [short_columns()]; `NULL` for `NULL`.
#' @keywords internal
abbreviate_columns <- function(table) {
    if (is.null(table)) return(NULL)
    names(table) <- short_columns(names(table))
    table
}


#' Legend of the Short Column Names
#'
#' Only the short names present in a table are explained; `sample` and
#' `date` need no explanation.
#'
#' @param columns Column names of the table(s).
#' @param lang Language code.
#'
#' @return `abbreviations_table()`: a data.frame with the name and its
#'   meaning, `NULL` for none. `abbreviations_text()`: one string, empty for
#'   none. `abbreviations_ui()`: a shiny tag, `NULL` for none.
#' @name abbreviations
#' @keywords internal
NULL

#' @rdname abbreviations
abbreviations_table <- function(columns, lang = 'en') {
    known <- setdiff(column_abbreviations(), c('sample', 'date'))
    shown <- unique(columns[columns %in% known])
    if (length(shown) == 0) return(NULL)
    out <- data.frame(shown, vapply(paste0('abbr.term_', gsub('.', '_', shown, fixed = TRUE)), tr, '', lang = lang,
                                    USE.NAMES = FALSE))
    names(out) <- c(tr('abbr.name', lang), tr('abbr.meaning', lang))
    out
}

#' @rdname abbreviations
abbreviations_text <- function(columns, lang = 'en') {
    legend <- abbreviations_table(columns, lang)
    if (is.null(legend)) return('')
    paste0(tr('abbr.title', lang), ': ', paste(legend[[1]], legend[[2]], sep = ' – ', collapse = '; '), '.')
}

#' @rdname abbreviations
abbreviations_ui <- function(columns, lang = 'en') {
    legend <- abbreviations_table(columns, lang)
    if (is.null(legend)) return(NULL)
    items <- lapply(seq_len(nrow(legend)), function(i) {
        shiny::span(class = 'abbr-item', shiny::tags$b(legend[[1]][i]), paste0(' – ', legend[[2]][i]))
    })
    shiny::div(class = 'abbr-legend', shiny::span(class = 'abbr-title', paste0(tr('abbr.title', lang), ':')), items)
}

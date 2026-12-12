# Tables of the report: well tables, background lines, compact codes with their legend, numbers as text,
# Word tables (flextable) and the status word of a diagnostic value.
# Key: report_result_tables(), background_lines(), report_code_map(), report_codes(), report_legend(),
# report_table_text(), report_flextable(), report_status_parts(). Used by report.R and report_word.R.

#' Tables of the Wells in the Report
#'
#' Without the exploration mode the wells give one table. In it (a column
#' `conc.est`) they give two, which a page holds: the sample result (the
#' measurement, `C` and the inclusion) and the exploratory values (`C.est`,
#' its interval and the value source); both keep the identification of the
#' wells, the dilution and the range status.
#'
#' @param wells Well-level results with the column names of [calculate()].
#'
#' @return A list with `result` and `estimates` (`NULL` without the
#'   exploration mode), their columns in display order (see
#'   [result_columns()]).
#' @keywords internal
report_result_tables <- function(wells) {
    if (is.null(wells)) return(list(result = NULL, estimates = NULL))
    columns <- result_columns(names(wells))
    if (!'conc.est' %in% columns) return(list(result = wells[, columns, drop = FALSE], estimates = NULL))
    estimates_only <- c('conc.est', 'conc.lower', 'conc.upper', 'value.source')
    result_only <- c('OD', 'OD.corrected', 'conc', 'included')
    list(result = wells[, setdiff(columns, estimates_only), drop = FALSE],
         estimates = wells[, setdiff(columns, result_only), drop = FALSE])
}


#' Background in the Report
#'
#' The roles subtracted, the wells used, their mean OD and SD, and the wells
#' excluded by the user from these roles.
#'
#' @param bg The `background` element of [calculate()] (see
#'   [background_summary()]).
#' @param lang Language code.
#' @param reasons Whether the excluded wells are listed with their reasons.
#'
#' @return A list of `line` blocks.
#' @keywords internal
background_lines <- function(bg, lang = 'en', reasons = FALSE) {
    line <- function(key, value) list(type = 'line', label = tr(key, lang), value = value)
    if (length(bg$roles) == 0) return(list(line('report.bg_type', tr('bg.none_subtracted', lang))))
    num <- function(x) if (is.na(x)) '\u2014' else sprintf('%.4f', x)
    excluded <- bg$wells[bg$wells$excluded & bg$wells$role %in% bg$roles, , drop = FALSE]
    c(list(line('report.bg_type', paste(role_labels(bg$roles, lang), collapse = ' + ')),
           line('report.bg_used', paste0(bg$n, '/', bg$n_roles)),
           line('report.bg_mean', if (isTRUE(bg$empty)) {
               tr('bg.unavailable', lang)
           } else {
               paste0(num(bg$mean), ' (\u00b1', num(bg$sd), ')')
           })),
      if (nrow(excluded) > 0) {
          list(line('report.excluded_wells', if (reasons) excluded_text(bg) else paste(excluded$key, collapse = ', ')))
      })
}


#' Compact Codes of the Report Tables
#'
#' The range status (`RS`), the value source (`VS`) and the inclusion
#' (`Inc`) of the tables of results, shortened for the width of a page; in
#' the precision of the replicates and the verdict on the dilutions, "No
#' result" becomes a dash with the range status of the wells in RS codes
#' (`"\u2013 (NS; A)"`) and "Not assessable" `"n/a"`. The confidence limits
#' of a value from the curve left without an interval (see [wide_interval()])
#' are a dash as well. The codes are the same in every language; the legend
#' explains them.
#'
#' @param table A table of results with the short column names (see
#'   [abbreviate_columns()]) and the translated values (see
#'   [localize_result()]), or `NULL`.
#' @param lang Language code.
#'
#' @return `report_code_map()`: for each column, a named character vector:
#'   the code of each key. `report_codes()`: a list with `data` (the table
#'   with the codes) and `used` (for each column, the keys of the codes in
#'   the table) and `columns` (the column names of the table).
#' @keywords internal
report_code_map <- function() {
    list(RS = c(ok = 'OK', above = 'A', below = 'B', missing = 'M', no_solution = 'NS', od_le_nc = 'BL',
                excluded = 'X', no_background = 'NB', no_range = 'NR', high_cv = 'HCV', nonlinear = 'DNL'),
         VS = c(Interp = 'I', Extrap = 'E', Subst = 'S', None = '\u2013'),
         Inc = c(inc_yes = 'Y', inc_no = 'N'),
         status = c(no_result = '\u2013', not_assessable = 'n/a', no_interval = '\u2013'))
}

#' @rdname report_code_map
report_codes <- function(table, lang = 'en') {
    if (is.null(table)) return(list(data = NULL, used = list(), columns = character(0)))
    map <- report_code_map()
    labels <- list(RS = vapply(names(map$RS), function(k) tr(paste0('flag.', k), lang), ''),
                   VS = stats::setNames(names(map$VS), names(map$VS)),
                   Inc = vapply(names(map$Inc), function(k) tr(paste0('value.', k), lang), ''))
    used <- list()
    # A value from the curve without an interval; a substituted value has none by definition
    value <- intersect(c('C.est', 'C'), names(table))
    limits <- intersect(c('C.low', 'C.up'), names(table))
    if (length(value) > 0 && length(limits) > 0) {
        none <- !is.na(table[[value[1]]]) & is.na(table[[limits[1]]])
        if ('VS' %in% names(table)) none <- none & !table$VS %in% labels$VS[['Subst']]
        if (any(none)) {
            table[limits] <- report_table_text(table[limits])
            table[none, limits] <- map$status[['no_interval']]
            used$status <- 'no_interval'
        }
    }
    # The precision of the replicates and the verdict on the dilutions
    no_result <- tr('summary.no_result', lang)
    not_assessable <- tr('value.not_assessable', lang)
    rs_keys <- stats::setNames(names(labels$RS), labels$RS)
    for (col in intersect(c(tr('col.precision', lang), tr('col.pass', lang)), names(table))) {
        table[[col]] <- vapply(as.character(table[[col]]), function(v) {
            if (is.na(v)) return(NA_character_)
            if (v == not_assessable) {
                used$status <<- unique(c(used$status, 'not_assessable'))
                return(map$status[['not_assessable']])
            }
            if (!startsWith(v, no_result)) return(v)
            used$status <<- unique(c(used$status, 'no_result'))
            reason <- sub('^[(](.*)[)]$', '\\1', trimws(substring(v, nchar(no_result) + 1)))
            if (!nzchar(reason)) return(map$status[['no_result']])
            parts <- strsplit(reason, '; ', fixed = TRUE)[[1]]
            k <- rs_keys[parts]
            used$RS <<- unique(c(used$RS, k[!is.na(k)]))
            paste0(map$status[['no_result']], ' (', paste(ifelse(is.na(k), parts, map$RS[k]), collapse = '; '), ')')
        }, '', USE.NAMES = FALSE)
    }
    for (col in intersect(setdiff(names(map), 'status'), names(table))) {
        keys <- stats::setNames(names(labels[[col]]), labels[[col]])
        values <- as.character(table[[col]])
        table[[col]] <- vapply(values, function(v) {
            if (is.na(v)) return(NA_character_)
            parts <- strsplit(v, '; ', fixed = TRUE)[[1]]
            k <- keys[parts]
            used[[col]] <<- unique(c(used[[col]], k[!is.na(k)]))
            paste(ifelse(is.na(k), parts, map[[col]][k]), collapse = '; ')
        }, '', USE.NAMES = FALSE)
    }
    list(data = table, used = used, columns = names(table))
}


#' Legend of the Report Tables
#'
#' The short column names of the tables (see [abbreviations_table()]); the
#' columns with compact codes list the codes used, in their order in
#' [report_code_map()].
#'
#' @param parts Outputs of [report_codes()] of the tables under the legend.
#' @param lang Language code.
#'
#' @return One string, empty for none.
#' @keywords internal
report_legend <- function(parts, lang = 'en') {
    columns <- unique(unlist(lapply(parts, `[[`, 'columns')))
    legend <- abbreviations_table(columns, lang)
    if (is.null(legend)) legend <- data.frame(character(0), character(0))
    map <- report_code_map()
    meaning <- function(col, key) {
        switch(col, RS = tr(paste0('flag.', key), lang), VS = tr(paste0('abbr.vs_', tolower(key)), lang),
               Inc = tr(paste0('value.', key), lang))
    }
    terms <- legend[[2]]
    for (col in intersect(c('RS', 'VS', 'Inc'), legend[[1]])) {
        i <- match(col, legend[[1]])
        if (col == 'VS') terms[i] <- tr('abbr.term_VS_report', lang)
        used <- unique(unlist(lapply(parts, function(p) p$used[[col]])))
        keys <- setdiff(names(map[[col]])[names(map[[col]]) %in% used], 'ok')
        if (length(keys) > 0) {
            # The dash of "no estimate" is quoted, not to be read as the separator
            shown <- ifelse(map[[col]][keys] == '\u2013', tr('abbr.code_dash', lang), map[[col]][keys])
            codes <- paste(shown, vapply(keys, function(k) meaning(col, k), ''), sep = ' \u2013 ')
            terms[i] <- paste0(terms[i], ' (', paste(codes, collapse = ', '), ')')
        }
    }
    status <- unique(unlist(lapply(parts, function(p) p$used$status)))
    status <- names(map$status)[names(map$status) %in% status]
    terms <- c(paste(legend[[1]], terms, sep = ' \u2013 '),
               vapply(status, function(k) tr(paste0('abbr.code_', k), lang), '', USE.NAMES = FALSE))
    paste0(tr('abbr.title', lang), ': ', paste(terms, collapse = '; '), '.')
}


#' Numbers of a Report Table as Text
#'
#' Each value with its own digits, without the trailing zeros that a common
#' format of the column would add (1540 rather than 1540.0); `NA` is empty.
#'
#' @param data A data.frame.
#'
#' @return The data.frame with character columns.
#' @keywords internal
report_table_text <- function(data) {
    data[] <- lapply(data, function(x) {
        if (is.numeric(x)) {
            vapply(x, function(v) {
                if (is.na(v)) '' else format(v, digits = 15, scientific = FALSE, drop0trailing = TRUE, trim = TRUE)
            }, '')
        } else {
            x <- as.character(x)
            ifelse(is.na(x), '', x)
        }
    })
    data
}


#' A Report Table for Word
#'
#' Aptos Narrow; the header in bold; thin lines above and under the header
#' and under the last row; alternate rows of values on a light grey
#' background; numbers aligned to the right. The header is repeated on each
#' page, and a row is not split between pages. With `merge`, the equal
#' cells of these columns are merged and each group is closed by a line,
#' without the shading.
#'
#' @param data A data.frame.
#' @param merge Indices of the columns whose equal cells are merged, or
#'   `NULL`.
#'
#' @param width Preferred fraction of the text width; zero uses the default.
#' @param font Font family of the table (the PDF report uses one installed,
#'   see [pdf_fonts()]).
#' @return A flextable.
#' @keywords internal
report_flextable <- function(data, merge = NULL, width = 0, font = 'Aptos Narrow') {
    # Numbers, also those given as text (the tables of the samples are formatted before), to the right; a dash
    # among them stands for a missing number
    numbers <- which(vapply(data, function(x) {
        if (is.numeric(x)) return(TRUE)
        x <- trimws(as.character(x))
        x <- x[!is.na(x) & nzchar(x) & x != '\u2013']
        length(x) > 0 && !anyNA(suppressWarnings(as.numeric(x)))
    }, TRUE))
    data <- report_table_text(data)
    thin <- officer::fp_border(width = 0.5, color = 'black')
    ft <- flextable::flextable(data)
    ft <- flextable::border_remove(ft)
    ft <- flextable::font(ft, fontname = font, part = 'all')
    ft <- flextable::fontsize(ft, size = 10, part = 'all')
    ft <- flextable::bold(ft, bold = FALSE, part = 'body')
    ft <- flextable::bold(ft, bold = TRUE, part = 'header')
    ft <- flextable::align(ft, align = 'left', part = 'all')
    if (length(numbers) > 0) ft <- flextable::align(ft, j = numbers, align = 'right', part = 'all')
    ft <- flextable::padding(ft, padding.top = 1, padding.bottom = 1, padding.left = 3, padding.right = 3,
                             part = 'all')
    ft <- flextable::hline_top(ft, border = thin, part = 'header')
    ft <- flextable::hline_bottom(ft, border = thin, part = 'header')
    ft <- flextable::hline_bottom(ft, border = thin, part = 'body')
    if (length(merge) > 0) {
        # Equal cells merged, each group closed by a line instead of the shading of every other row
        ft <- flextable::merge_v(ft, j = merge)
        ft <- flextable::valign(ft, j = merge, valign = 'top', part = 'body')
        ends <- which(c(data[[merge[1]]][-1] != data[[merge[1]]][-nrow(data)], FALSE))
        if (length(ends) > 0) {
            ft <- flextable::hline(ft, i = ends, border = officer::fp_border(width = 0.25, color = 'grey50'))
        }
    } else if (nrow(data) > 1) {
        ft <- flextable::bg(ft, i = seq(2, nrow(data), by = 2), bg = '#F2F2F2', part = 'body')
    }
    # A row is not split between two pages
    flextable::set_table_properties(ft, layout = 'autofit', width = width, opts_word = list(split = FALSE))
}


#' Split a Diagnostic Value into the Status Word and Its Explanation
#' @keywords internal
report_status_parts <- function(item) {
    colors <- c(passed = '#146C43', failed = '#B42318')
    if (length(item$status) != 1L || !item$status %in% names(colors) ||
        length(item$status_text) != 1L || !startsWith(item$value, item$status_text)) return(NULL)
    list(label = item$status_text, rest = substring(item$value, nchar(item$status_text) + 1L),
         color = unname(colors[item$status]))
}

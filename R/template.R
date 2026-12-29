# Table-format data template: concentrations of the standard (dilution series, typed values) and
# the template workbook (make_template()).

#' Concentrations of a Standard Dilution Series
#'
#' @param start Highest concentration.
#' @param step Dilution step (> 1).
#' @param n.levels Number of levels (>= 3).
#'
#' @return Numeric vector rounded to 3 significant digits.
#' @keywords internal
standard_series <- function(start, step, n.levels) {
    if (!is.numeric(start) || length(start) != 1 || is.na(start) || start <= 0) {
        lin_abort('error.template_start')
    }
    if (!is.numeric(step) || length(step) != 1 || is.na(step) || step <= 1) {
        lin_abort('error.template_step')
    }
    if (!is.numeric(n.levels) || length(n.levels) != 1 || is.na(n.levels) || n.levels < 3) {
        lin_abort('error.template_levels')
    }
    # More levels than wells of the largest plate
    if (n.levels > 384) lin_abort('error.template_levels_max', max = 384)
    signif(start / step^(0:(n.levels - 1)), 3)
}


#' Concentrations of the Standard Typed by the User
#'
#' Numbers separated by spaces, commas or semicolons, in the order of the
#' levels (`S1`, `S2`, ...). The decimal mark is the point: a comma always
#' separates, and a text such as `2,5 1,25`, where it is evidently a decimal
#' mark, is refused.
#'
#' @param text Text typed or pasted.
#'
#' @return `parse_standard_values()`: numeric vector, not rounded.
#'   `format_standard_values()`: the text of the values.
#' @keywords internal
parse_standard_values <- function(text) {
    text <- trimws(or(text, ''), whitespace = '[\\h\\v]')
    # A comma inside a number while the numbers are separated by something else
    if (grepl('[0-9],[0-9]', text) && grepl('[0-9.]([\\h\\v]+|[\\h\\v]*;[\\h\\v]*)[0-9.]', text, perl = TRUE)) {
        lin_abort('error.standard_values_comma')
    }
    x <- strsplit(text, '[\\h\\v,;]+', perl = TRUE)[[1]]
    x <- x[nzchar(x)]
    values <- suppressWarnings(as.numeric(x))
    bad <- !is.finite(values)
    if (any(bad)) lin_abort('error.standard_values_number', values = paste(unique(x[bad]), collapse = ', '))
    if (any(values == 0)) lin_abort('error.standard_values_zero')
    if (any(values < 0)) lin_abort('error.std_conc_positive')
    if (anyDuplicated(values)) {
        lin_abort('error.standard_values_repeated', values = format_standard_values(unique(values[duplicated(values)])))
    }
    if (length(values) < 3) lin_abort('error.template_levels')
    if (length(values) > 384) lin_abort('error.template_levels_max', max = 384)
    values
}

#' @rdname parse_standard_values
#' @param x Numeric vector.
format_standard_values <- function(x) {
    paste(vapply(x, format, '', digits = 15), collapse = ', ')
}


#' Create Experiment Data Template
#'
#' @param start Highest standard concentration.
#' @param step Dilution step of the standard series (> 1).
#' @param n.standard Number of replicate standard series.
#' @param n.sample Number of sample rows.
#' @param n.levels Number of standard concentration levels.
#' @param standards Position of the standard rows: `"before"` or `"after"` the samples.
#'
#' @return A data.frame with columns `sample.name`, `sample.date`, `type`,
#'   `dilution`, `conc` and `OD`. Empty cells are `NA`, so they are written as
#'   blank cells to Excel and CSV files.
#' @export
#' @examples
#' make_template(start = 100, step = 3, n.standard = 3, n.sample = 15)
make_template <- function(start = 100, step = 2,
                          n.standard = 2, n.sample = 10, n.levels = 7,
                          standards = c('before', 'after')) {
    standards <- match.arg(standards)
    titration <- standard_series(start, step, n.levels)

    standard_part <- data.frame(
        type = rep(c(rep('standard', n.levels), 'blank'), times = n.standard),
        dilution = NA_real_,
        conc = rep(c(titration, NA_real_), times = n.standard)
    )
    sample_part <- data.frame(
        type = rep('sample', n.sample),
        dilution = rep(1, n.sample),
        conc = NA_real_
    )
    template <- if (standards == 'before') rbind(standard_part, sample_part) else
        rbind(sample_part, standard_part)

    data.frame(sample.name = NA_character_,
               sample.date = NA_character_,
               type = template$type,
               dilution = template$dilution,
               conc = template$conc,
               OD = NA_real_)
}

sample_path <- function(...) {
    system.file('extdata', ..., package = 'LinearityApp', mustWork = TRUE)
}

sample_files <- c(
    bca = 'bca_semicolon.csv',
    elisa = 'elisa_smicb_comma.csv',
    griess = 'griess.xlsx'
)

load_sample <- function(name) {
    read_table(sample_path(sample_files[[name]])) |>
        check_input_file() |>
        format_input_table()
}

# Criteria that accept any calibration: for tests of the arithmetic on plates too small for the
# default number of levels, since a rejected calibration gives no value for the sample result
accept_any <- function() qc_criteria(min_levels = 0, min_fraction = 0)

# Synthetic data set: standards follow OD = f(conc) exactly, wash-buffer blank = 0.05
synthetic_data <- function(f, conc = c(1, 2, 4, 8, 16, 32), sample_od = 0.5,
                           nc = 0.05) {
    rbind(
        data.frame(sample.name = NA, sample.date = NA, type = 'standard',
                   dilution = NA, conc = rep(conc, 2), OD = rep(f(conc), 2) + nc),
        data.frame(sample.name = NA, sample.date = NA, type = 'blank',
                   dilution = NA, conc = NA, OD = c(nc, nc)),
        data.frame(sample.name = paste0('S', seq_along(sample_od)), sample.date = NA,
                   type = rep('sample', length(sample_od)), dilution = 1, conc = NA,
                   OD = sample_od + nc)
    )
}

# The labelled values of report blocks: the items of the parameter blocks and the single lines, named by label
report_values <- function(blocks) {
    items <- unlist(lapply(blocks, function(b) {
        if (identical(b$type, 'params')) b$items else if (identical(b$type, 'line')) list(b)
    }), recursive = FALSE)
    stats::setNames(vapply(items, `[[`, '', 'value'), vapply(items, `[[`, '', 'label'))
}

# 96-well layout with the standard series in the first columns and samples X1...Xn at the top of column `col`
samples_apart <- function(n.levels, n.standard, n, col = n.standard + 1, ...) {
    layout <- LinearityApp:::plate_layout_codes(96, n.levels, n.standard, 0, ...)
    layout[seq_len(n), col] <- paste0('X', seq_len(n))
    layout
}

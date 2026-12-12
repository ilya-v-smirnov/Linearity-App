# Plate map (HTML grid coloured by well type, editable in the template step) and summary of imported data.
# Key: plate_map(), plate_types_legend(), well_types_ui(), data_plate_grids(), data_counts(), data_summary_ui().
# Fill by other variables: plate_fill.R. JS: inst/app/www/plate-editor.js, plate-highlight.js.

#' Plate Map
#'
#' An HTML grid of a plate with wells coloured by type. An editable map lets
#' the user select wells (see `inst/app/www/plate-editor.js`).
#'
#' @param codes Character matrix of well codes with row and column names
#'   (see [plate_layout_codes()]).
#' @param values Optional numeric (or character) matrix of the same shape
#'   shown under the codes.
#' @param types Optional character matrix of well types; by default derived
#'   from the codes (see [classify_codes()]).
#' @param lang Language code.
#' @param editable Whether wells can be selected.
#' @param colours Optional character matrix of fill colours (see
#'   [plate_fill()]): the wells are coloured by it instead of by type, white
#'   where it is `NA`.
#' @param keys Optional character matrix of keys: hovering or clicking a well
#'   or a legend item with a key highlights all wells with that key (see
#'   `inst/app/www/plate-highlight.js`).
#' @param legend Optional list of legend items replacing the legend of the
#'   types.
#' @param locked Optional logical matrix: wells that cannot be selected on an
#'   editable map, drawn in grey. The titles of the other wells then repeat
#'   their values, which may not fit in the well.
#'
#' @return A shiny tag.
#' @keywords internal
plate_map <- function(codes, values = NULL, types = NULL, lang = 'en', editable = FALSE,
                      colours = NULL, keys = NULL, legend = NULL, locked = NULL) {
    if (is.null(types)) {
        types <- matrix(classify_codes(codes), nrow = nrow(codes), dimnames = dimnames(codes))
    }
    header <- shiny::tags$tr(
        shiny::tags$th(class = 'plate-corner'),
        lapply(colnames(codes), function(col) shiny::tags$th(class = 'plate-col', `data-col` = col, col))
    )
    rows <- lapply(seq_len(nrow(codes)), function(i) {
        row <- rownames(codes)[i]
        cells <- lapply(seq_len(ncol(codes)), function(j) {
            well <- paste0(row, colnames(codes)[j])
            code <- codes[i, j]
            type <- types[i, j]
            lock <- if (!is.null(locked) && locked[i, j]) 'locked'
            if (is.na(code)) {
                return(shiny::tags$td(class = paste(c('well-empty', lock), collapse = ' '), title = well,
                                      `data-well` = well))
            }
            value <- if (!is.null(values) && !is.na(values[i, j])) {
                v <- values[i, j]
                shiny::div(class = 'well-value', if (is.numeric(v)) format(signif(v, 3)) else v)
            }
            key <- if (!is.null(keys) && !is.na(keys[i, j])) keys[i, j]
            if (is.null(colours)) {
                class <- paste0('well-', if (is.na(type)) 'unknown' else tolower(type))
                style <- NULL
            } else {
                class <- if (is.na(colours[i, j])) 'well-none' else 'well-filled'
                style <- if (!is.na(colours[i, j])) paste0('background:', colours[i, j])
            }
            title <- if (!is.null(locked) && !is.na(values[i, j])) paste0(well, ': ', values[i, j]) else well
            shiny::tags$td(class = paste(c(class, lock), collapse = ' '), style = style, title = title,
                           `data-well` = well, `data-key` = key,
                           shiny::div(class = 'well-code', code), value)
        })
        shiny::tags$tr(shiny::tags$th(class = 'plate-row', `data-row` = row, row), cells)
    })

    if (is.null(legend)) legend <- plate_types_legend(types, lang, keyed = !is.null(keys))
    n_empty <- sum(is.na(codes))
    if (n_empty > 0) {
        legend <- c(legend, list(shiny::span(class = 'legend-item well-empty',
                                             paste0(tr('data.type_empty', lang), ' (', n_empty, ')'))))
    }

    shiny::div(
        class = 'plate-map-wrap',
        shiny::tags$table(class = paste('plate-map', if (ncol(codes) > 12) 'plate-384',
                                        if (editable) 'editable'),
                          shiny::tags$thead(header), shiny::tags$tbody(rows)),
        shiny::div(class = 'plate-legend', legend)
    )
}


#' Legend of the Well Types
#'
#' @param types Character matrix of well types.
#' @param lang Language code.
#' @param keyed Whether the items highlight the wells of their type.
#'
#' @return A list of tags, one per type on the plate, with the number of wells.
#' @keywords internal
plate_types_legend <- function(types, lang = 'en', keyed = FALSE) {
    legend_types <- well_types()
    counts <- vapply(legend_types, function(x) sum(types == x, na.rm = TRUE), 0)
    lapply(legend_types[counts > 0], function(type) {
        shiny::span(class = paste0('legend-item well-', tolower(type)), `data-key` = if (keyed) type,
                    paste0(tr(paste0('data.type_', tolower(type)), lang), ' (', counts[[type]], ')'))
    })
}


#' Types of Wells Explained
#'
#' What each type of well the template editor places is, its code and what
#' the app does with it: the samples and quality controls, the blanks and the
#' zero calibrator, the no-capture controls (see [well_types()]).
#'
#' @param lang Language code.
#'
#' @return A shiny tag.
#' @keywords internal
well_types_ui <- function(lang = 'en') {
    groups <- list(
        list(key = 'template.group_samples', types = c('sample', 'QC'), codes = c('X1, X2, ...', 'QC1, QC2, ...')),
        list(key = 'template.group_blanks', types = c('blank', 'chromogen_blank', 'blank_sample', 'zero'),
             codes = c('B', 'CB', 'BS', 'Z')),
        list(key = 'template.group_controls', types = control_types(), codes = c('NCC-W', 'NCC-X3', 'NCC-S3'))
    )
    item <- function(type, code) {
        key <- tolower(type)
        shiny::tags$li(
            class = 'well-type-item',
            shiny::span(class = paste0('legend-item well-', key), code),
            shiny::div(class = 'well-type-text',
                       shiny::strong(tr(paste0('data.type_', key), lang)), ' ',
                       tr(paste0('wells.', key, '_about'), lang),
                       shiny::div(class = 'well-type-use text-muted', tr(paste0('wells.', key, '_use'), lang)))
        )
    }
    shiny::div(
        class = 'well-types',
        shiny::h5(tr('wells.title', lang)),
        lapply(groups, function(g) {
            shiny::tagList(shiny::div(class = 'well-types-group', tr(g$key, lang)),
                           shiny::tags$ul(class = 'well-types-list', mapply(item, g$types, g$codes, SIMPLIFY = FALSE,
                                                                            USE.NAMES = FALSE)))
        })
    )
}


#' Plate Grids of Imported Data
#'
#' @param data Validated data with a `well` column.
#' @param fill Optional fill of the wells, [plate_fill()] of `data`.
#'
#' @return A list of matrices `codes`, `values` and `types`, or `NULL` when the
#'   data has no wells. With `fill`, `values` holds its texts and the list has
#'   the matrices `colours` (`NULL` when the fill keeps the colours of the
#'   types) and `keys`, and its `legend`.
#' @keywords internal
data_plate_grids <- function(data, fill = NULL) {
    if (!'well' %in% names(data) || all(is.na(data$well))) return(NULL)
    row <- toupper(sub('^([A-Za-z]+).*$', '\\1', data$well))
    col <- suppressWarnings(as.integer(sub('^[A-Za-z]+', '', data$well)))
    size <- if (any(row > 'H' | nchar(row) > 1, na.rm = TRUE) || any(col > 12, na.rm = TRUE)) 384 else 96
    dims <- plate_dims(size)
    empty <- matrix(NA_character_, nrow = length(dims$rows), ncol = length(dims$cols),
                    dimnames = list(dims$rows, as.character(dims$cols)))
    codes <- types <- empty
    values <- matrix(NA_real_, nrow = nrow(empty), ncol = ncol(empty), dimnames = dimnames(empty))
    idx <- cbind(match(row, dims$rows), match(col, dims$cols))
    ok <- stats::complete.cases(idx)
    code <- if ('id' %in% names(data)) data$id else rep(NA_character_, nrow(data))
    code[is.na(code)] <- data$type[is.na(code)]
    codes[idx[ok, , drop = FALSE]] <- code[ok]
    types[idx[ok, , drop = FALSE]] <- data$type[ok]
    values[idx[ok, , drop = FALSE]] <- data$OD[ok]
    out <- list(codes = codes, values = values, types = types)
    if (is.null(fill)) return(out)
    grid <- function(x) {
        m <- empty
        m[idx[ok, , drop = FALSE]] <- as.character(x)[ok]
        m
    }
    out$values <- grid(fill$text)
    out$colours <- if (!is.null(fill$colour)) grid(fill$colour)
    out$keys <- grid(fill$key)
    out$legend <- fill$legend
    out
}


#' Order of Wells
#'
#' @param well Well names, e.g. `c("B1", "A2")`.
#' @param by `"column"` (A1, B1, ..., A2, B2, ...) or `"row"` (A1, A2, ...,
#'   B1, B2, ...).
#'
#' @return Integer permutation (as [order()]); missing wells come last.
#' @keywords internal
well_order <- function(well, by = 'column') {
    row <- match(toupper(sub('[0-9]+$', '', well)), LETTERS)
    col <- suppressWarnings(as.integer(sub('^[A-Za-z]+', '', well)))
    if (by == 'row') order(row, col) else order(col, row)
}


#' Columns that Identify a Sample
#'
#' `sample.name`, `sample.date` and any additional columns, i.e. all columns
#' except the technical ones (`well`, `type`, `dilution`, `conc`, `OD`, the
#' well code `id` and the legacy replicate number `rep`).
#'
#' @param data Input data.
#'
#' @return Character vector of column names.
#' @keywords internal
sample_columns <- function(data) {
    setdiff(names(data), c('well', 'type', 'dilution', 'conc', 'OD', 'OD.corrected', 'OD.le.blank', 'id', 'rep'))
}


#' Summary Counts of Imported Data
#'
#' @param data Validated data.
#'
#' @return A named integer vector: `wells`, `levels`, `series`, `samples`
#'   (distinct combinations of [sample_columns()] among the samples), `qc`
#'   (distinct QC codes, or nominal concentrations without codes) and `blanks`.
#' @keywords internal
data_counts <- function(data) {
    is_type <- function(x) !is.na(data$type) & data$type == x
    std <- data[is_type('standard'), , drop = FALSE]
    smp <- data[is_type('sample'), sample_columns(data), drop = FALSE]
    qc_key <- if ('id' %in% names(data)) data$id[is_type('QC')] else data$conc[is_type('QC')]
    n_levels <- length(unique(std$conc))
    c(wells = nrow(data),
      levels = n_levels,
      series = if (n_levels > 0) as.integer(round(nrow(std) / n_levels)) else 0L,
      samples = if (ncol(smp) > 0) nrow(unique(smp)) else nrow(smp),
      qc = length(unique(qc_key)),
      blanks = sum(is_background(data$type)))
}


#' Summary Tiles
#'
#' @param counts Output of [data_counts()].
#' @param has_wells Whether the data come from a plate (label "wells" or "rows").
#' @param lang Language code.
#'
#' @return A shiny tag.
#' @keywords internal
data_summary_ui <- function(counts, has_wells, lang) {
    tile <- function(value, key) {
        shiny::div(class = 'stat-tile', shiny::div(class = 'stat-value', value),
                   shiny::div(class = 'stat-label', tr(key, lang)))
    }
    shiny::div(class = 'stat-tiles',
               tile(counts[['wells']], if (has_wells) 'data.n_wells' else 'data.n_rows'),
               tile(paste0(counts[['levels']], ' \u00d7 ', counts[['series']]), 'data.n_standards'),
               tile(counts[['samples']], 'data.n_samples'),
               tile(counts[['qc']], 'data.n_qc'),
               tile(counts[['blanks']], 'data.n_blanks'))
}

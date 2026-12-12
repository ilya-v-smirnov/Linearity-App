# Layers of the template: the values of a column of the data (sample.name, sample.date, dilution, columns of the
# user, OD) given per well in the app: available wells, checks, placing a list, moving with the layout, the table.
# Key: layer_wells(), layer_grid(), parse_layer_values(), spread_values(), layer_rows(), carry_values(),
# parse_od(), grids_table(), layers_table(). Used by mod_layers.R, mod_template.R; grids_table() also by plate_maps.R.

#' Layers of the Template
#'
#' A layer holds the values of one column of the data set on the plate: a
#' character matrix of the shape of the layout (see [plate_layout_codes()]),
#' `NA` in the wells without a value. The layers are `sample.name`,
#' `sample.date`, `dilution`, `OD` and any column added by the user.
#'
#' The wells open to a layer depend on the layout: the samples for the name
#' and the date, the samples and the quality controls for the dilution (a QC
#' without one is not diluted), all used wells for `OD` and the columns of the
#' user. A no-capture control with a sample takes the name, the date and the
#' dilution of its sample. Values in other wells are kept but not used: they
#' are back when the well gets its type again.
#'
#' @param layout Character matrix of well codes.
#' @param name Name of the layer (the column).
#' @param values Character matrix of values.
#'
#' @return `sample_layers()`: the names of the layers of the samples.
#'   `layer_wells()`: logical matrix, the wells open to the layer.
#'   `layer_required()`: those to be filled in (without the QC).
#'   `layer_grid()`: the values used, with those of the no-capture controls.
#'   `layer_linked()`: logical matrix, the wells that take the value of a sample.
#'   `layer_count()`: the numbers of filled wells and of wells to be filled.
#'   `fit_grid()`: the values on a plate of the size of the layout.
#' @name plate_layers
#' @keywords internal
NULL

#' @rdname plate_layers
sample_layers <- function() c('sample.name', 'sample.date', 'dilution')

#' @rdname plate_layers
layer_wells <- function(layout, name) {
    out <- !is.na(layout)
    if (name %in% sample_layers()) {
        type <- classify_codes(layout)
        out[] <- type %in% c('sample', if (name == 'dilution') 'QC')
    }
    out
}

#' @rdname plate_layers
layer_required <- function(layout, name) {
    out <- layer_wells(layout, name)
    out & !(name == 'dilution' & classify_codes(layout) %in% 'QC')
}

#' @rdname plate_layers
layer_linked <- function(layout, name) {
    out <- !is.na(layout)
    out[] <- name %in% sample_layers() & classify_codes(layout) %in% 'ncc_sample'
    out
}

#' @rdname plate_layers
layer_grid <- function(values, layout, name) {
    out <- fit_grid(values, layout)
    out[!layer_wells(layout, name)] <- NA
    linked <- which(layer_linked(layout, name))
    out[linked] <- out[match(sub('^NCC-', '', layout[linked]), layout)]
    out
}

#' @rdname plate_layers
layer_count <- function(values, layout, name) {
    required <- layer_required(layout, name)
    c(filled = sum(required & !is.na(layer_grid(values, layout, name))), all = sum(required))
}

#' @rdname plate_layers
fit_grid <- function(values, layout) {
    out <- layout
    out[] <- NA_character_
    if (is.null(values)) return(out)
    r <- seq_len(min(nrow(values), nrow(layout)))
    c <- seq_len(min(ncol(values), ncol(layout)))
    out[r, c] <- values[r, c]
    out
}


#' Names of the Wells of a Layout
#'
#' @param layout Character matrix with row and column names.
#'
#' @return Character matrix of well names (`A1`, ...) of the same shape.
#' @keywords internal
well_grid <- function(layout) {
    out <- layout
    out[] <- outer(rownames(layout), colnames(layout), paste0)
    out
}


#' Check the Name of a New Layer
#'
#' The name becomes the name of a column and of a sheet: up to 31 characters,
#' none of `[ ] : * ? / \`, not a column of the app and not the name of another
#' layer (whatever the case of the letters).
#'
#' @param name Name typed by the user.
#' @param existing Names of the layers of the template.
#'
#' @return The name without surrounding spaces; an error when it cannot be used.
#' @keywords internal
check_layer_name <- function(name, existing = character(0)) {
    name <- gsub('\\s+', ' ', trimws(or(name, '')))
    if (!nzchar(name)) lin_abort('error.layer_name_empty')
    if (nchar(name) > 31 || grepl("[][*?:/\\\\]|^'|'$", name)) lin_abort('error.layer_name_chars')
    # "History" is a name Excel keeps for itself
    reserved <- c(sample_layers(), well_value_columns(), sample_value_columns(), dilution_value_columns(),
                  'code', 'target', '.key', 'history')
    if (tolower(name) %in% tolower(reserved)) lin_abort('error.layer_name_reserved', name = name)
    if (tolower(name) %in% tolower(existing)) lin_abort('error.layer_name_exists', name = name)
    name
}


#' Values Typed for a Layer
#'
#' One value per line or per cell of a range copied from a spreadsheet; the
#' dilutions also separated by spaces or semicolons. A dilution is a factor:
#' `10`, `2.5`, `2,5`, or `1:10` and `1/10`, which are read as 10. A date
#' written as `3.12.2026`, `2026-12-03` or the number Excel stores becomes
#' `03.12.2026`; other texts are kept, a number alone is refused. `X` is
#' refused: in the template it marks a cell to be filled in.
#'
#' @param text Text typed or pasted.
#' @param x Character vector of single values.
#' @param name Name of the layer.
#'
#' @return `parse_layer_values()`: a list of `values`, distinct and in the order
#'   given, and `bad`, the values refused. `clean_layer_values()`: the values in
#'   the form in which they are kept, `NA` for those refused and the empty ones.
#' @keywords internal
parse_layer_values <- function(text, name) {
    x <- unlist(strsplit(or(text, ''), if (name == 'dilution') '[\r\n\t; ]+' else '[\r\n\t]+'))
    x <- trimws(as.character(x))
    x <- x[nzchar(x)]
    clean <- clean_layer_values(x, name)
    list(values = unique(clean[!is.na(clean)]), bad = unique(x[is.na(clean)]))
}

#' @rdname parse_layer_values
clean_layer_values <- function(x, name) {
    x <- trimws(x)
    if (name == 'dilution') {
        factor <- suppressWarnings(as.numeric(sub(',', '.', sub('^1[:/]', '', x), fixed = TRUE)))
        return(plain_numbers(ifelse(is.finite(factor) & factor > 0, factor, NA)))
    }
    if (name == 'sample.date') x <- clean_dates(x)
    x[toupper(x) %in% c('X', '')] <- NA
    x
}

#' @rdname parse_layer_values
clean_dates <- function(x) {
    number <- suppressWarnings(as.numeric(x))
    serial <- number %in% 20000:80000   # 1954 to 2119
    iso <- grepl('^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}$', x)
    local <- grepl('^[0-9]{1,2}[.][0-9]{1,2}[.]([0-9]{2}|[0-9]{4})$', x)
    date <- rep(as.Date(NA), length(x))
    date[serial] <- as.Date(number[serial], origin = '1899-12-30')
    date[iso] <- as.Date(x[iso], format = '%Y-%m-%d')
    date[local] <- as.Date(sub('[.]([0-9]{2})$', '.20\\1', x[local]), format = '%d.%m.%Y')
    # A day that does not exist and a bare number are not dates; another text is left to the user
    ifelse(serial | iso | local | !is.na(number), format(date, '%d.%m.%Y'), x)
}


#' Wells of the Same Samples
#'
#' @param layout Character matrix of well codes.
#' @param wells Names of the selected wells.
#' @param name Name of the layer.
#' @param replicates Whether the other replicates of the selected samples are
#'   added.
#'
#' @return Names of the wells open to the layer.
#' @keywords internal
layer_targets <- function(layout, wells, name, replicates = TRUE) {
    names <- well_grid(layout)
    chosen <- names %in% wells
    if (replicates) chosen <- chosen | (is_sample_code(layout) & layout %in% layout[chosen])
    names[chosen & layer_wells(layout, name)]
}


#' Place a List of Values on the Plate
#'
#' The values are given to the samples in the order of filling, each to `per`
#' samples in a row; the replicates of a sample share its value. With
#' `replicates = FALSE`, and for the wells that are not samples, the value is
#' given well by well. `cycle` starts the list again when it ends, e.g. the
#' same dilutions for each sample.
#'
#' @param layout Character matrix of well codes.
#' @param wells Names of the wells to fill.
#' @param values The values.
#' @param per Number of samples in a row with the same value.
#' @param cycle Whether the list is repeated.
#' @param by Filling direction: `"column"` or `"row"`.
#' @param replicates Whether the replicates share the value.
#'
#' @return A list: `values`, a character vector named by the wells (those left
#'   without a value are not in it), `empty`, the number of samples or wells
#'   left without a value, and `unused`, the number of values not placed.
#' @keywords internal
spread_values <- function(layout, wells, values, per = 1, cycle = FALSE, by = 'column', replicates = TRUE) {
    names <- well_grid(layout)
    order <- fill_order(layout, by)
    order <- order[names[order] %in% wells]
    unit <- if (replicates) ifelse(is_sample_code(layout[order]), layout[order], names[order]) else names[order]
    k <- match(unit, unique(unit))
    n_units <- length(unique(unit))
    step <- (k - 1) %/% max(1, per) + 1
    if (cycle) step <- (step - 1) %% length(values) + 1
    out <- stats::setNames(values[step], names[order])
    placed <- !is.na(out)
    list(values = out[placed], empty = length(unique(unit[!placed])),
         unused = if (cycle) 0 else max(0, length(values) - ceiling(n_units / max(1, per))))
}


#' Samples Whose Replicates Differ
#'
#' @param values Character matrix of the values of a layer.
#' @param layout Character matrix of well codes.
#' @param name Name of the layer.
#'
#' @return Codes of the samples whose wells have different values (or a value
#'   in some of the wells only).
#' @keywords internal
layer_split_samples <- function(values, layout, name) {
    grid <- layer_grid(values, layout, name)
    is_sample <- is_sample_code(layout)
    if (!any(is_sample)) return(character(0))
    n <- tapply(grid[is_sample], layout[is_sample], function(x) length(unique(x)))
    codes <- names(n)[n > 1]
    codes[order(as.integer(sub('^X', '', codes)))]
}


#' Rows of the List of a Layer
#'
#' The list under the plate map has a row for each code of the wells open to
#' the layer: `X1` and its value. A code whose wells have different values, and
#' every code with `replicates = FALSE`, has a row for each well, so that
#' nothing is made equal unseen. The samples come first, then the quality
#' controls, the standards and the other wells, each by number.
#'
#' @param values Character matrix of the values of the layer.
#' @param layout Character matrix of well codes.
#' @param name Name of the layer.
#' @param replicates Whether the wells of one code share a row.
#' @param rows Result of `layer_rows()`.
#' @param others Named list of the values of the other layers (see
#'   [layer_grid()]).
#'
#' @return `layer_rows()`: a data frame with the `code`, the `wells` (their
#'   names separated by spaces) and the `value` (`NA` for none).
#'   `layer_context()`: a data frame with a column of texts for each of `others`,
#'   the values in the wells of the row; different ones separated by a slash.
#' @keywords internal
layer_rows <- function(values, layout, name, replicates = TRUE) {
    grid <- layer_grid(values, layout, name)
    wells <- well_grid(layout)
    index <- fill_order(layout, 'row')
    index <- index[layer_wells(layout, name)[index]]
    if (length(index) == 0) {
        return(data.frame(code = character(0), wells = character(0), value = character(0)))
    }
    kind <- sub('[0-9]+$', '', layout[index])
    number <- suppressWarnings(as.integer(sub('^.*[^0-9]', '', layout[index])))
    place <- match(kind, c('X', 'QC', 'S', 'Z', 'B', 'BS', 'CB'), nomatch = 99)
    index <- index[order(place, kind, number, seq_along(index))]
    code <- layout[index]
    differ <- tapply(grid[index], code, function(x) length(unique(x)) > 1)
    unit <- ifelse(!replicates | as.vector(differ[code]), paste(code, index), code)
    of_row <- split(index, factor(unit, unique(unit)))
    data.frame(code = code[!duplicated(unit)],
               wells = vapply(of_row, function(i) paste(wells[i], collapse = ' '), ''),
               value = vapply(of_row, function(i) grid[i[1]], ''), row.names = NULL)
}

#' @rdname layer_rows
layer_context <- function(rows, layout, others) {
    index <- lapply(strsplit(rows$wells, ' ', fixed = TRUE), match, well_grid(layout))
    out <- lapply(others, function(grid) {
        vapply(index, function(i) {
            x <- unique(grid[i])
            if (all(is.na(x))) '' else paste(ifelse(is.na(x), '\u2013', x), collapse = ' / ')
        }, '')
    })
    as.data.frame(out, optional = TRUE)
}


#' Carry the Values of a Layer to a New Layout
#'
#' When the layout is built again from its parameters, the values follow the
#' code of the well (the first replicate of `X3`, the second well of `S1`).
#' Those whose code is not on the new layout are kept in `memory` and come back
#' with it, e.g. while a number of samples is being typed.
#'
#' @param values Character matrix of values.
#' @param from,to The layouts before and after.
#' @param memory Values by code and replicate (named character vector) from
#'   earlier calls.
#'
#' @return A list with the new `values` and `memory`.
#' @keywords internal
carry_values <- function(values, from, to, memory = character(0)) {
    keys <- function(layout) {
        order <- fill_order(layout, 'row')
        order <- order[!is.na(layout[order])]
        code <- layout[order]
        rep <- stats::ave(seq_along(code), code, FUN = seq_along)
        list(index = order, key = paste0(code, '#', rep))
    }
    old <- keys(from)
    memory[old$key] <- fit_grid(values, from)[old$index]
    memory <- memory[!is.na(memory)]
    new <- keys(to)
    out <- fit_grid(NULL, to)
    out[new$index] <- unname(memory[new$key])
    list(values = out, memory = memory)
}


#' Read Optical Densities Pasted as Text
#'
#' The text copied from the export of a plate reader or a spreadsheet: cells
#' separated by tabs, semicolons or spaces (commas when the decimal mark is a
#' point). A grid with its row letters and column numbers is found anywhere in
#' the text and placed by them; numbers alone are placed from the well
#' `start` on, to the right and down.
#'
#' @param text The text.
#' @param layout Character matrix of the plate (its size and well names).
#' @param start Name of the well of the first number.
#'
#' @return A list: `values`, a character vector named by the wells pasted (`NA`
#'   for a cell without a number), and `bad`, the texts that are not numbers,
#'   named by their wells. An error when the text has no numbers or goes
#'   beyond the plate.
#' @keywords internal
parse_od <- function(text, layout, start = 'A1') {
    m <- text_cells(text)
    if (length(m) == 0) lin_abort('error.od_empty')
    number <- function(x) suppressWarnings(as.numeric(sub(',', '.', x, fixed = TRUE)))
    labelled <- labelled_grid(m)
    if (!is.null(labelled)) {
        m <- labelled
        start <- 'A1'
    } else {
        letters_first <- nrow(m) > 1 && ncol(m) > 1 && identical(toupper(m[, 1]), LETTERS[seq_len(nrow(m))])
        if (letters_first) m <- m[, -1, drop = FALSE]
        numbers_first <- nrow(m) > 1 && ncol(m) > 2 && identical(m[1, ], as.character(seq_len(ncol(m))))
        if (numbers_first) m <- m[-1, , drop = FALSE]
        if (letters_first || numbers_first) start <- 'A1'
    }
    if (all(is.na(number(m)))) lin_abort('error.od_empty')
    row <- match(sub('[0-9]+$', '', start), rownames(layout)) + seq_len(nrow(m)) - 1
    col <- match(sub('^[A-Z]+', '', start), colnames(layout)) + seq_len(ncol(m)) - 1
    if (anyNA(c(row, col)) || max(row) > nrow(layout) || max(col) > ncol(layout)) {
        lin_abort('error.od_size', size = paste(dim(m), collapse = '\u00d7'), start = start,
                  plate = paste(dim(layout), collapse = '\u00d7'))
    }
    wells <- as.vector(well_grid(layout)[row, col])
    x <- as.vector(m)
    value <- number(x)
    out <- ifelse(is.na(value), NA_character_, sub(',', '.', x, fixed = TRUE))
    bad <- !is.na(x) & is.na(value)
    list(values = stats::setNames(out, wells), bad = stats::setNames(x[bad], wells[bad]))
}


#' Cells of a Pasted Text
#'
#' @param text The text.
#'
#' @return Character matrix, `NA` for an empty cell; the rows and columns
#'   without any text at the edges are dropped.
#' @keywords internal
text_cells <- function(text) {
    lines <- unlist(strsplit(or(text, ''), '\r\n|\r|\n'))
    lines <- lines[nzchar(trimws(lines))]
    if (length(lines) == 0) return(matrix(character(0), 0, 0))
    any_has <- function(x) any(grepl(x, lines, fixed = TRUE))
    sep <- if (any_has('\t')) '\t' else if (any_has(';')) ';' else if (any_has(',') && any_has('.')) ',' else '[ ]+'
    cells <- strsplit(if (sep == '[ ]+') trimws(lines) else lines, sep)
    n <- max(lengths(cells))
    # Column numbers over a column of letters, separated by spaces: the empty corner is lost
    if (sep == '[ ]+' && n > 2 && identical(cells[[1]], as.character(seq_len(n - 1)))) cells[[1]] <- c('', cells[[1]])
    m <- t(vapply(cells, function(x) c(trimws(x), rep('', n - length(x))), character(n)))
    if (n == 1) m <- matrix(m, ncol = 1)
    m[m == ''] <- NA
    filled <- which(colSums(!is.na(m)) > 0)
    if (length(filled) == 0) return(matrix(character(0), 0, 0))
    unname(m[, min(filled):max(filled), drop = FALSE])
}


#' Table of the Wells from the Grids of a Plate
#'
#' @param type Character matrix of the types of the wells with row and column
#'   names; a well with a type is a row of the table.
#' @param grids Named list of character matrices of the same shape, one per
#'   column.
#' @param problems Problems found so far (see [add_problem()]).
#'
#' @return The normalized table (see [normalize_table()]) with the attribute
#'   `problems`.
#' @keywords internal
grids_table <- function(type, grids, problems = empty_problems()) {
    used <- which(!is.na(type))
    rows <- (used - 1) %% nrow(type) + 1
    cols <- (used - 1) %/% nrow(type) + 1
    used <- used[order(rows, cols)]
    out <- data.frame(well = well_grid(type)[used], type = type[used])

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
            values <- convert_text(values)
        }
        out[[col]] <- values
    }

    out <- normalize_table(out)
    attr(out, 'problems') <- problems
    out
}


#' Numbers Read as Text, Labels Kept
#'
#' A column of a grid is numeric when every value is written as the number
#' itself. A label made of digits (`001`, `1.10`) is not a number: the column
#' stays text. The long fractions with which Excel stores a number
#' (`1.1000000000000001`) are shortened in either case.
#'
#' @param x Character vector.
#'
#' @return An integer, numeric or character vector.
#' @keywords internal
convert_text <- function(x) {
    number <- suppressWarnings(as.numeric(x))
    short <- vapply(number, function(v) {
        if (is.na(v)) NA_character_ else
            format(v, digits = 15, scientific = FALSE, drop0trailing = TRUE, trim = TRUE)
    }, '', USE.NAMES = FALSE)
    stored <- !is.na(short) & nchar(gsub('[^0-9]', '', x)) >= 16
    x[stored] <- short[stored]
    given <- !is.na(x)
    if (all(!is.na(short[given]) & short[given] == x[given])) return(utils::type.convert(x, as.is = TRUE))
    x
}


#' Data Set from the Layers of the Template
#'
#' The data of a plate filled in the app, the same as read from the plate maps
#' workbook filled in with these values (see [read_plate_maps()]). A sample
#' without a name is named by its code, so that the samples stay apart.
#'
#' @param layout Character matrix of well codes.
#' @param conc Concentrations of the standard levels.
#' @param qc_conc Nominal concentrations of the quality controls.
#' @param layers Named list of the values of the layers (character matrices),
#'   `OD` among them.
#'
#' @return The table with the attribute `problems`; validate it with
#'   [check_assay()].
#' @keywords internal
layers_table <- function(layout, conc, qc_conc = numeric(0), layers = list()) {
    grids <- lapply(stats::setNames(names(layers), names(layers)), function(name) {
        layer_grid(layers[[name]], layout, name)
    })
    problems <- empty_problems()

    code <- sub('^NCC-', '', layout)
    named <- layer_wells(layout, 'sample.name') | layer_linked(layout, 'sample.name')
    name <- if (is.null(grids$sample.name)) fit_grid(NULL, layout) else grids$sample.name
    unnamed <- named & is.na(name)
    if (any(unnamed)) {
        name[unnamed] <- code[unnamed]
        codes <- unique(code[unnamed])
        problems <- add_problem(problems, 'warning', NULL, 'warning.sample_unnamed',
                                codes = codes[order(as.integer(sub('^X', '', codes)))])
    }
    grids$sample.name <- name

    stray <- is.na(layout) & !is.na(fit_grid(layers$OD, layout))
    if (any(stray)) {
        problems <- add_problem(problems, 'warning', loc_sheet('OD'), 'warning.values_without_type',
                                wells = well_grid(layout)[stray])
    }
    # A QC without a dilution is not diluted, as in a table without the column
    if (!is.null(grids$dilution)) {
        grids$dilution[classify_codes(layout) %in% 'QC' & is.na(grids$dilution)] <- '1'
    }
    # A layer of the user without any value adds nothing to the data
    empty <- vapply(grids, function(g) all(is.na(g)), logical(1))
    grids <- grids[!empty | names(grids) %in% c(sample_layers(), 'OD')]

    w <- layout_wells(layout, conc, qc_conc = qc_conc)
    grids$conc <- fit_grid(NULL, layout)
    grids$conc[match(w$well, well_grid(layout))] <- ifelse(is.na(w$conc), NA, format(w$conc, digits = 15, trim = TRUE))
    type <- layout
    type[] <- type_names(classify_codes(layout))
    grids_table(type, grids[c(intersect(c('sample.name', 'sample.date', 'dilution', 'conc'), names(grids)),
                              setdiff(names(grids), c(sample_layers(), 'conc', 'OD')), 'OD')], problems)
}

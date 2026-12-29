# Plate workbook format: reading sheets and grids, problems with their locations, well codes and types,
# layout generation and editing for the template step, plate template workbook.
# Key: read_plate(), classify_codes(), well_types(), plate_layout_codes(), edit_layout(), make_plate_template().

#' Plate Format
#'
#' The plate workbook has the sheets:
#'
#' * `OD` - optical densities as a plate grid (rows A, B, ...; columns 1, 2, ...),
#'   pasted from the plate reader export;
#' * `Layout` - the same grid with well codes: `S1`...`Sn` standards, `B`
#'   wash-buffer blank, `CB` chromogen blank, `BS` blank sample, `Z`
#'   zero calibrator, `NC` negative control (files of earlier versions),
#'   `NCC-W`, `NCC-X3`, `NCC-S3` no-capture controls with wash buffer, with a
#'   sample (here `X3`) or with a calibrator level (here `S3`), `QC...` quality
#'   controls (e.g. `QC-L`), `X1`...`Xn` samples (or any id listed on the
#'   `Samples` sheet); empty cells are not used (see [well_types()]);
#' * `Standards` - columns `level` (`S1` or `1`) and `conc`;
#' * `Samples` - columns `id`, `name`, `dilution` and any metadata (e.g. `date`);
#' * `QC` - columns `id` and `conc` (nominal concentration).
#'
#' Sheet names may be in any supported language (see [supported_languages()]);
#' column names and well codes are the same in all languages. Replicates are
#' wells with the same code.
#'
#' @name plate_format
NULL


#' Plate Dimensions
#'
#' @param size 96 or 384.
#'
#' @return A list with `rows` (letters) and `cols` (integers).
#' @keywords internal
plate_dims <- function(size = 96) {
    switch(as.character(size),
           '96' = list(rows = LETTERS[1:8], cols = 1:12),
           '384' = list(rows = LETTERS[1:16], cols = 1:24),
           stop('Plate size must be 96 or 384', call. = FALSE))
}


#' Names of a Plate Sheet in All Languages
#' @keywords internal
sheet_names <- function(kind) {
    unique(vapply(supported_languages(), function(l) tr(paste0('plate.sheet_', kind), l), ''))
}


#' Find a Sheet of a Given Kind
#' @keywords internal
find_sheet <- function(sheets, kind) {
    hit <- sheets[tolower(sheets) %in% tolower(sheet_names(kind))]
    if (length(hit) == 0) NA_character_ else hit[1]
}


#' Is the File a Plate Workbook?
#'
#' @param path File path.
#'
#' @return `TRUE` for an `.xlsx` file with a layout sheet.
#' @keywords internal
is_plate_workbook <- function(path) {
    tolower(tools::file_ext(path)) == 'xlsx' &&
        !is.na(find_sheet(readxl::excel_sheets(path), 'layout'))
}


#' Read a Plate Grid from a Sheet
#'
#' Finds a cell `A` (row label) with `1` (column label) diagonally above it and
#' reads the grid of consecutive row letters and column numbers. The grid may
#' start anywhere on the sheet.
#'
#' @param path File path.
#' @param sheet Sheet name.
#'
#' @return A character matrix with row names (letters) and column names (numbers).
#' @keywords internal
read_grid <- function(path, sheet) {
    raw <- suppressMessages(readxl::read_excel(path, sheet = sheet, col_names = FALSE,
                                               col_types = 'text', .name_repair = 'minimal'))
    m <- unname(as.matrix(raw))
    if (length(m) == 0) lin_abort('error.plate_no_grid', sheet = sheet)
    m <- trimws(m)
    m[!is.na(m) & m == ''] <- NA
    grid <- labelled_grid(m)
    if (is.null(grid)) lin_abort('error.plate_no_grid', sheet = sheet)
    grid
}


#' Find a Grid with Row Letters and Column Numbers
#'
#' @param m Character matrix of cells, `NA` for an empty one.
#'
#' @return The grid (see [read_grid()]), or `NULL` when there is none.
#' @keywords internal
labelled_grid <- function(m) {
    starts <- which(!is.na(m) & toupper(m) == 'A', arr.ind = TRUE)
    for (k in seq_len(nrow(starts))) {
        r <- starts[k, 1]
        c <- starts[k, 2]
        if (r < 2 || c >= ncol(m) || !identical(m[r - 1, c + 1], '1')) next

        n_rows <- 0
        while (r + n_rows <= nrow(m) && n_rows < 26 &&
               identical(toupper(m[r + n_rows, c]), LETTERS[n_rows + 1])) {
            n_rows <- n_rows + 1
        }
        n_cols <- 0
        while (c + n_cols + 1 <= ncol(m) && identical(m[r - 1, c + n_cols + 1], as.character(n_cols + 1))) {
            n_cols <- n_cols + 1
        }
        grid <- m[r:(r + n_rows - 1), (c + 1):(c + n_cols), drop = FALSE]
        dimnames(grid) <- list(LETTERS[seq_len(n_rows)], seq_len(n_cols))
        return(grid)
    }
    NULL
}


#' Read an Optional Table Sheet
#' @keywords internal
read_sheet_table <- function(path, sheet) {
    if (is.na(sheet)) return(NULL)
    tab <- as.data.frame(readxl::read_excel(path, sheet = sheet))
    names(tab) <- tolower(trimws(names(tab)))
    tab
}


#' Problems Found in Input Data
#'
#' Problems are kept as a list of records with `severity` (`"error"` or
#' `"warning"`), `location` (a `lin_message` or `NULL`) and `message`
#' (a `lin_message`). See [problems_table()] for display.
#'
#' @param problems A list of problems.
#' @param severity `"error"` or `"warning"`.
#' @param location A `lin_message` describing the location, or `NULL`.
#' @param key,... Message key and parameters.
#'
#' @return `empty_problems()` returns an empty list, `add_problem()` the list
#'   with a new problem.
#' @name problems
#' @keywords internal
NULL

#' @rdname problems
empty_problems <- function() list()

#' @rdname problems
add_problem <- function(problems, severity, location, key, ...) {
    c(problems, list(list(severity = severity, location = location,
                          message = lin_message(key, ...))))
}


#' Location Messages
#' @keywords internal
loc_well <- function(well) lin_message('location.well', well = well)

#' @rdname loc_well
loc_wells <- function(wells) {
    if (length(wells) == 1) loc_well(wells) else lin_message('location.wells', wells = wells)
}

#' @rdname loc_well
loc_rows <- function(rows) {
    if (length(rows) == 1) loc_row(rows) else lin_message('location.rows', rows = rows)
}

#' @rdname loc_well
loc_row <- function(row) lin_message('location.row', row = row)

#' @rdname loc_well
loc_sheet <- function(sheet) lin_message('location.sheet', sheet = sheet)


#' Classify Well Codes
#'
#' @param code Upper-case well codes.
#' @param sample_ids Upper-case sample ids from the Samples sheet.
#'
#' @return Character vector of types (`NA` for unknown codes).
#' @keywords internal
classify_codes <- function(code, sample_ids = character(0)) {
    type <- rep(NA_character_, length(code))
    type[grepl('^X[0-9]+$', code) | code %in% sample_ids] <- 'sample'
    type[grepl('^QC', code)] <- 'QC'
    # The blanks, the zero calibrator and the negative control are separate roles
    type[code %in% c('B', 'BLANK')] <- 'blank'
    type[code == 'BS'] <- 'blank_sample'
    type[code == 'CB'] <- 'chromogen_blank'
    type[code == 'NC'] <- 'NC'
    type[grepl('^S[0-9]+$', code)] <- 'standard'
    type[code %in% c('Z', 'ZERO', 'S0')] <- 'zero'
    # No-capture controls: with the wash buffer, with a sample or with a calibrator level named in the code
    target <- sub('^NCC-', '', code)
    is_ncc <- !is.na(code) & grepl('^NCC-', code)
    type[is_ncc & (grepl('^X[0-9]+$', target) | target %in% sample_ids)] <- 'ncc_sample'
    type[is_ncc & grepl('^S[0-9]+$', target)] <- 'ncc_standard'
    type[is_ncc & target == 'W'] <- 'ncc_wash'
    type
}


#' Types of Wells
#'
#' The types of the wells a plate can hold, in the order of the legends and
#' tables:
#'
#' * `standard`, `QC` and `sample`;
#' * background roles (see [background_roles()]): `blank` (wash-buffer blank:
#'   the full assay with the wash buffer at the sample step; in colorimetric
#'   assays the reagents without sample), `chromogen_blank` (the chromogen and
#'   the stop solution, the background of the reading step), `blank_sample`
#'   (matrix without analyte taken through the assay), `zero` (zero calibrator)
#'   and `NC` (negative control, files of earlier versions);
#' * no-capture controls (see [control_types()]).
#'
#' @return Character vector of well types.
#' @keywords internal
well_types <- function() {
    c('standard', background_roles(), control_types(), 'QC', 'sample')
}


#' Types of the No-Capture Controls
#'
#' Wells on a blocked surface without the capture antibody: `ncc_wash` (the
#' detection system with the wash buffer instead of a sample), `ncc_sample`
#' (with a sample) and `ncc_standard` (with a calibrator level). They are
#' neither background nor calibration wells; their analysis is not done yet.
#'
#' @return Character vector of well types.
#' @keywords internal
control_types <- function() c('ncc_wash', 'ncc_sample', 'ncc_standard')


#' Names of the Well Types in the Templates
#'
#' The names written in the column `type` of a long table and on the sheet
#' `type` of a plate maps workbook, read back by [normalize_table()].
#'
#' @param type Well types (see [well_types()]).
#'
#' @return Character vector of names.
#' @keywords internal
type_names <- function(type) {
    names <- c(blank = 'wash buffer blank', chromogen_blank = 'chromogen blank', blank_sample = 'blank sample',
               ncc_wash = 'no-capture wash', ncc_sample = 'no-capture sample', ncc_standard = 'no-capture calibrator')
    out <- unname(names[type])
    ifelse(is.na(out), type, out)
}


#' Read a Plate Workbook
#'
#' Converts a plate workbook (see [plate_format]) into the table used by the
#' calculations: one row per well with columns `well`, `type`, `id`,
#' `sample.name`, `dilution`, `conc`, `OD` and sample metadata.
#'
#' @param path Path to the `.xlsx` file.
#'
#' @return A data.frame with an attribute `problems` (warnings and errors found
#'   while reading; see [check_assay()]).
#' @export
#' @examples
#' path <- system.file('extdata', 'bca_plate.xlsx', package = 'LinearityApp')
#' head(read_plate(path))
read_plate <- function(path) {
    sheets <- readxl::excel_sheets(path)
    layout_sheet <- find_sheet(sheets, 'layout')
    od_sheet <- find_sheet(sheets, 'od')
    if (is.na(layout_sheet)) lin_abort('error.plate_sheet_missing', sheet = tr('plate.sheet_layout', 'en'))
    if (is.na(od_sheet)) lin_abort('error.plate_sheet_missing', sheet = tr('plate.sheet_od', 'en'))

    layout <- read_grid(path, layout_sheet)
    od <- read_grid(path, od_sheet)
    if (!identical(dim(layout), dim(od))) {
        lin_abort('error.plate_size_mismatch',
                  layout = paste(dim(layout), collapse = 'x'), od = paste(dim(od), collapse = 'x'))
    }

    problems <- empty_problems()
    wells <- data.frame(
        well = as.vector(outer(rownames(layout), colnames(layout), paste0)),
        row = rep(seq_len(nrow(layout)), times = ncol(layout)),
        col = rep(seq_len(ncol(layout)), each = nrow(layout)),
        code = toupper(as.vector(layout)),
        od_raw = as.vector(od)
    )
    wells <- wells[order(wells$row, wells$col), ]

    # Optical densities: decimal comma allowed, text values become missing
    wells$OD <- suppressWarnings(as.numeric(sub(',', '.', wells$od_raw, fixed = TRUE)))
    bad_od <- !is.na(wells$od_raw) & is.na(wells$OD) & !is.na(wells$code)
    for (i in which(bad_od)) {
        problems <- add_problem(problems, 'warning', loc_well(wells$well[i]),
                                'warning.od_not_numeric', value = wells$od_raw[i])
    }
    orphan <- !is.na(wells$od_raw) & is.na(wells$code)
    if (any(orphan)) {
        problems <- add_problem(problems, 'warning', NULL, 'warning.od_without_code',
                                wells = wells$well[orphan])
    }
    wells <- wells[!is.na(wells$code), ]

    standards <- read_sheet_table(path, find_sheet(sheets, 'standards'))
    samples <- read_sheet_table(path, find_sheet(sheets, 'samples'))
    qc <- read_sheet_table(path, find_sheet(sheets, 'qc'))

    sample_ids <- if (!is.null(samples) && 'id' %in% names(samples)) {
        toupper(trimws(as.character(samples$id)))
    } else {
        character(0)
    }

    wells$type <- classify_codes(wells$code, sample_ids)
    for (i in which(is.na(wells$type))) {
        problems <- add_problem(problems, 'error', loc_well(wells$well[i]),
                                'error.unknown_code', code = wells$code[i])
    }
    wells <- wells[!is.na(wells$type), ]

    out <- data.frame(well = wells$well, type = wells$type, id = wells$code,
                      sample.name = NA_character_, dilution = NA_real_, conc = NA_real_,
                      OD = wells$OD)

    # Standards
    is_std <- out$type %in% 'standard'
    if (any(is_std)) {
        std_conc <- stats::setNames(numeric(0), character(0))
        if (!is.null(standards) && all(c('level', 'conc') %in% names(standards))) {
            level <- toupper(trimws(as.character(standards$level)))
            level <- ifelse(grepl('^[0-9]+$', level), paste0('S', level), level)
            std_conc <- stats::setNames(suppressWarnings(as.numeric(standards$conc)), level)
        } else {
            problems <- add_problem(problems, 'error', loc_sheet(tr('plate.sheet_standards', 'en')),
                                    'error.sheet_columns', columns = c('level', 'conc'))
        }
        out$conc[is_std] <- unname(std_conc[out$id[is_std]])
        # A no-capture control with a calibrator takes the concentration of its level
        is_ncc_std <- out$type %in% 'ncc_standard'
        out$conc[is_ncc_std] <- unname(std_conc[sub('^NCC-', '', out$id[is_ncc_std])])
    }

    # Quality controls
    is_qc <- out$type %in% 'QC'
    if (any(is_qc)) {
        qc_conc <- stats::setNames(numeric(0), character(0))
        if (!is.null(qc) && all(c('id', 'conc') %in% names(qc))) {
            qc_conc <- stats::setNames(suppressWarnings(as.numeric(qc$conc)),
                                       toupper(trimws(as.character(qc$id))))
        }
        out$conc[is_qc] <- unname(qc_conc[out$id[is_qc]])
        out$dilution[is_qc] <- 1
        out$sample.name[is_qc] <- out$id[is_qc]
    }

    # Samples and their metadata; a no-capture control with a sample takes those of its sample
    is_sample <- out$type %in% 'sample'
    is_ncc_sample <- out$type %in% 'ncc_sample'
    linked <- is_sample | is_ncc_sample
    link <- ifelse(is_ncc_sample, sub('^NCC-', '', out$id), out$id)
    out$dilution[linked] <- 1
    out$sample.name[linked] <- link[linked]
    for (id in setdiff(unique(link[is_ncc_sample]), out$id[is_sample])) {
        problems <- add_problem(problems, 'warning', NULL, 'warning.ncc_sample_not_on_plate', id = id)
    }
    if (!is.null(samples) && 'id' %in% names(samples)) {
        samples$id <- sample_ids
        names(samples)[names(samples) == 'name'] <- 'sample.name'
        names(samples)[names(samples) == 'date'] <- 'sample.date'
        idx <- match(link, samples$id)
        if ('sample.name' %in% names(samples)) {
            nm <- as.character(samples$sample.name[idx])
            use <- linked & !is.na(nm) & nzchar(nm)
            out$sample.name[use] <- nm[use]
        }
        if ('dilution' %in% names(samples)) {
            described <- linked & !is.na(idx)
            dil <- suppressWarnings(as.numeric(samples$dilution[idx]))
            out$dilution[described] <- dil[described]
        }
        meta <- setdiff(names(samples), c('id', 'sample.name', 'dilution'))
        for (col in meta) {
            out[[col]] <- samples[[col]][idx]
            out[[col]][!linked] <- NA
        }
        for (id in setdiff(unique(out$id[is_sample]), samples$id)) {
            problems <- add_problem(problems, 'warning', NULL, 'warning.sample_not_described', id = id)
        }
        for (id in setdiff(samples$id[!is.na(samples$id)], out$id)) {
            problems <- add_problem(problems, 'warning', NULL, 'warning.sample_not_on_plate', id = id)
        }
    } else if (any(is_sample)) {
        problems <- add_problem(problems, 'warning', NULL, 'warning.no_samples_sheet')
    }

    rownames(out) <- NULL
    out <- format_input_table(out)
    attr(out, 'problems') <- problems
    out
}


#' Arrange Codes on a Plate
#'
#' Each standard series (levels `S1...Sn` followed by a wash-buffer blank `B` or
#' a zero calibrator `Z`) starts in a new column (`by = "column"`) or row
#' (`by = "row"`), side by side. Series longer than a column (row) go on
#' together in the next ones: with two series of 9 levels, `S1...S8` fill
#' columns 1 and 2, `S9` and the blank go to columns 3 and 4. Samples placed
#' after the standards take the free wells from
#' the one after the first series on, also those left on the lines of the
#' standards; standards placed after the samples start on a new line. The
#' replicates of a sample stand side by side (see [place_samples()]); samples
#' are numbered `X1...XN` in the order of filling.
#'
#' @param size Plate size: 96 or 384.
#' @param n.levels Number of standard levels.
#' @param n.standard Number of standard series.
#' @param n.sample Number of samples.
#' @param sample_reps Replicates per sample (wells with the same code).
#' @param by Filling direction: `"column"` or `"row"`.
#' @param standards Position of the standards: `"before"` or `"after"` the samples.
#' @param series_blank Code of the well after each standard series: `"B"`
#'   (wash-buffer blank) or `"Z"` (zero calibrator).
#' @param sample_dir Direction of the replicates of a sample: `"horizontal"`
#'   (in one row) or `"vertical"` (in one column).
#'
#' @return A character matrix of well codes with row and column names.
#' @keywords internal
plate_layout_codes <- function(size, n.levels, n.standard, n.sample, sample_reps = 1,
                               by = c('column', 'row'), standards = c('before', 'after'),
                               series_blank = c('B', 'Z'), sample_dir = c('horizontal', 'vertical')) {
    by <- match.arg(by)
    standards <- match.arg(standards)
    series_blank <- match.arg(series_blank)
    sample_dir <- match.arg(sample_dir)
    dims <- plate_dims(size)
    n_wells <- length(dims$rows) * length(dims$cols)
    # Reject absurd numbers before any vector of that length is built
    counts <- c(n.levels, n.standard, n.sample, sample_reps)
    if (!is.numeric(counts) || anyNA(counts) || any(counts < 0) || (n.sample > 0 && sample_reps < 1)) {
        lin_abort('error.template_counts')
    }
    too_small <- function() {
        lin_abort('error.plate_too_small', size = size,
                  n = format(n.standard * (n.levels + 1) + n.sample * sample_reps, scientific = FALSE))
    }
    if (any(counts > n_wells)) too_small()
    line <- if (by == 'column') length(dims$rows) else length(dims$cols)
    # The series stand side by side, a line each; a series longer than a line goes on in the lines after
    # those of all the series. sprintf(), unlike paste0(), gives no code for zero levels
    series <- c(sprintf('S%d', seq_len(n.levels)), series_blank)
    k <- seq_along(series) - 1
    # Positions of the first series in the order of filling; the other series are on the next lines
    first <- (k %/% line) * n.standard * line + k %% line + 1
    wells <- rep(first, times = n.standard) + rep((seq_len(n.standard) - 1) * line, each = length(series))
    std_used <- max(c(0, wells))
    if (std_used > n_wells) too_small()
    std <- rep(NA_character_, std_used)
    std[wells] <- rep(series, times = n.standard)
    grid <- matrix(NA_character_, nrow = length(dims$rows), ncol = length(dims$cols),
                   dimnames = list(dims$rows, dims$cols))
    order <- fill_order(grid, by)
    place <- function(grid, from) {
        placed <- place_samples(grid, n.sample, by, sample_reps, sample_dir, from = from)
        if (placed$n < n.sample) too_small()
        placed$grid
    }
    if (standards == 'before') {
        grid[order[seq_len(std_used)]] <- std[seq_len(std_used)]
        # the samples take the free wells from the one after the blank of the first series, so that they move
        # along the filling direction with every level added
        grid <- place(grid, if (n.standard > 0) max(first) + 1 else 1)
    } else {
        grid <- place(grid, 1)
        used <- which(!is.na(grid[order]))
        start <- if (length(used) > 0) ceiling(max(used) / line) * line else 0
        if (start + std_used > n_wells) too_small()
        grid[order[start + seq_len(std_used)]] <- std[seq_len(std_used)]
    }
    renumber_samples(grid, by)
}


#' Place New Samples on a Layout
#'
#' Each new sample takes `reps` empty wells side by side: in one row
#' (`direction = "horizontal"`) or in one column (`"vertical"`). Its first
#' well is taken in the order of filling, from the position `from` of that
#' order and, when `wrap`, then from the start of the plate. The new samples
#' get temporary codes `X.1`, `X.2`, ... (see [renumber_samples()]).
#'
#' @param grid Character matrix of well codes.
#' @param n Number of new samples.
#' @param by Filling direction: `"column"` or `"row"`.
#' @param reps Replicates per sample.
#' @param direction `"horizontal"` or `"vertical"`.
#' @param from Position in the order of filling of the first well tried.
#' @param wrap Whether the wells before `from` are tried afterwards.
#'
#' @return A list: `grid`, the edited matrix, and `n`, the number of samples
#'   placed (fewer than asked when the plate has no room).
#' @keywords internal
place_samples <- function(grid, n, by = 'column', reps = 1, direction = 'horizontal', from = 1, wrap = FALSE) {
    order <- fill_order(grid, by)
    total <- length(order)
    anchors <- if (from <= total) order[from:total] else integer(0)
    if (wrap) anchors <- c(anchors, order[seq_len(min(from - 1, total))])
    step <- seq_len(reps) - 1
    dr <- if (direction == 'vertical') step else rep(0, reps)
    dc <- if (direction == 'vertical') rep(0, reps) else step
    placed <- 0
    for (a in anchors) {
        if (placed >= n) break
        r <- (a - 1) %% nrow(grid) + 1 + dr
        c <- (a - 1) %/% nrow(grid) + 1 + dc
        if (any(r > nrow(grid)) || any(c > ncol(grid))) next
        idx <- (c - 1) * nrow(grid) + r
        if (any(!is.na(grid[idx]))) next
        placed <- placed + 1
        grid[idx] <- paste0('X.', placed)
    }
    list(grid = grid, n = placed)
}


#' Grow Samples from Selected Wells
#'
#' Each selected well starts a sample whose `reps` replicates go to the right
#' of it (`direction = "horizontal"`) or down from it (`"vertical"`). The
#' selected wells are taken in the order of the rows (horizontally) or of the
#' columns (vertically); a well already taken by an earlier sample starts none.
#' A sample stops at the edge of the plate and at a used well that is not
#' selected, so it may have fewer replicates.
#'
#' @param grid Character matrix of well codes.
#' @param idx Linear (column-major) indices of the selected wells.
#' @param reps Replicates per sample.
#' @param direction `"horizontal"` or `"vertical"`.
#'
#' @return The matrix with the new samples under temporary codes `X.1`,
#'   `X.2`, ... (see [renumber_samples()]).
#' @keywords internal
grow_samples <- function(grid, idx, reps = 1, direction = 'horizontal') {
    n_row <- nrow(grid)
    r <- (idx - 1) %% n_row + 1
    c <- (idx - 1) %/% n_row + 1
    idx <- idx[if (direction == 'vertical') order(c, r) else order(r, c)]
    # the selected wells are replaced
    grid[idx] <- NA_character_
    k <- 0
    for (start in idx) {
        if (!is.na(grid[start])) next
        k <- k + 1
        row <- (start - 1) %% n_row + 1
        col <- (start - 1) %/% n_row + 1
        for (i in seq_len(max(1, reps)) - 1) {
            rr <- row + if (direction == 'vertical') i else 0
            cc <- col + if (direction == 'vertical') 0 else i
            if (rr > n_row || cc > ncol(grid) || !is.na(grid[rr, cc])) break
            grid[rr, cc] <- paste0('X.', k)
        }
    }
    grid
}


#' Linear Indices of a Grid in the Order of Filling
#'
#' @param grid A matrix.
#' @param by `"column"` or `"row"`.
#'
#' @return Integer vector of linear (column-major) indices.
#' @keywords internal
fill_order <- function(grid, by = 'column') {
    idx <- matrix(seq_along(grid), nrow = nrow(grid))
    if (by == 'row') as.vector(t(idx)) else as.vector(idx)
}


#' Edit Wells of a Plate Layout
#'
#' Selected wells become standards (one level `Sk`, or levels `S1...Sn`
#' assigned in the order of filling and repeated as needed), blanks of a kind (`B`, `CB`, `BS`), zero
#' calibrators (`Z`), no-capture controls (`NCC-W`, `NCC-Xk` with sample `Xk`,
#' `NCC-Sk` with calibrator level `Sk`), quality controls of one level (`QC1`,
#' `QC2`, ...), samples (each selected well starts one, see
#' [grow_samples()]) or empty wells. Samples are then renumbered
#' `X1...XN` in the order of filling, and the no-capture controls follow their
#' sample.
#'
#' @param grid Character matrix of well codes (see [plate_layout_codes()]).
#' @param wells Well names, e.g. `c("A1", "B1")`.
#' @param action `"standard"`, `"blank"`, `"chromogen_blank"`, `"blank_sample"`,
#'   `"zero"`, `"ncc_wash"`, `"ncc_sample"`, `"ncc_standard"`, `"qc"`,
#'   `"sample"` or `"empty"`.
#' @param n.levels Number of standard levels.
#' @param by Filling direction: `"column"` or `"row"`.
#' @param qc_level Level of the quality control (for `action = "qc"`), the
#'   number of the sample (`"ncc_sample"`) or of the calibrator level
#'   (`"ncc_standard"`).
#' @param std_level Level of the standard (`action = "standard"`); `0` assigns
#'   the levels `S1...Sn` in the order of filling.
#' @param sample_reps Replicates of the sample started by each selected well
#'   (`action = "sample"`).
#' @param sample_dir Direction of the replicates: `"horizontal"` or `"vertical"`.
#'
#' @return The edited matrix.
#' @keywords internal
edit_layout <- function(grid, wells, action = c('standard', 'blank', 'chromogen_blank', 'blank_sample', 'zero',
                                                'ncc_wash', 'ncc_sample', 'ncc_standard', 'qc', 'sample', 'empty'),
                        n.levels = 7, by = 'column', qc_level = 1, std_level = 0, sample_reps = 1,
                        sample_dir = 'horizontal') {
    action <- match.arg(action)
    well_names <- outer(rownames(grid), colnames(grid), paste0)
    order <- fill_order(grid, by)
    selected <- order[well_names[order] %in% wells]
    n <- length(selected)
    if (action == 'sample') return(renumber_samples(grow_samples(grid, selected, sample_reps, sample_dir), by))
    grid[selected] <- switch(action,
                             standard = if (std_level >= 1) rep(paste0('S', std_level), n) else
                                 paste0('S', (seq_along(selected) - 1) %% n.levels + 1),
                             blank = rep('B', n),
                             chromogen_blank = rep('CB', n),
                             blank_sample = rep('BS', n),
                             zero = rep('Z', n),
                             ncc_wash = rep('NCC-W', n),
                             ncc_sample = rep(paste0('NCC-X', qc_level), n),
                             ncc_standard = rep(paste0('NCC-S', qc_level), n),
                             qc = rep(paste0('QC', qc_level), n),
                             empty = rep(NA_character_, n))
    renumber_samples(grid, by)
}


#' Remove Quality Controls Above a Number of Levels
#'
#' @param grid Character matrix of well codes.
#' @param n Number of QC levels to keep (`QC1...QCn`).
#'
#' @return The matrix with the wells of other QC levels emptied.
#' @keywords internal
trim_qc <- function(grid, n) {
    level <- suppressWarnings(as.integer(sub('^QC', '', grid)))
    grid[!is.na(grid) & grepl('^QC', grid) & (is.na(level) | level > n)] <- NA
    grid
}


#' Nominal Concentrations of the Quality Controls on a Layout
#'
#' @param codes Well codes.
#' @param qc_conc Nominal concentrations of the levels `QC1`, `QC2`, ...
#'
#' @return Numeric vector: the nominal concentration of `QCk` wells, `NA`
#'   for other wells and for levels without a concentration.
#' @keywords internal
qc_nominal <- function(codes, qc_conc = numeric(0)) {
    level <- suppressWarnings(as.integer(sub('^QC', '', codes)))
    ok <- !is.na(codes) & grepl('^QC[0-9]+$', codes) & !is.na(level) & level <= length(qc_conc)
    out <- rep(NA_real_, length(codes))
    out[ok] <- qc_conc[level[ok]]
    out
}


#' Renumber Samples of a Layout in the Order of Filling
#'
#' A sample is the set of wells with one code (`Xk`, or a temporary code
#' `X.k` of a new sample); the samples are numbered `X1...XN` in the order of
#' filling of their first well, so the replicates keep one code. The
#' no-capture controls with a sample (`NCC-Xk`) follow the number of their
#' sample; those of a sample no longer on the layout are emptied.
#' @keywords internal
renumber_samples <- function(grid, by = 'column') {
    order <- fill_order(grid, by)
    code <- grid[order]
    is_sample <- is_sample_code(code)
    old <- unique(code[is_sample])
    new <- paste0('X', seq_along(old))
    grid[order[is_sample]] <- new[match(code[is_sample], old)]
    ncc <- which(!is.na(grid) & grepl('^NCC-X[0-9]+$', grid))
    if (length(ncc) > 0) {
        target <- new[match(sub('^NCC-', '', grid[ncc]), old)]
        grid[ncc] <- ifelse(is.na(target), NA_character_, paste0('NCC-', target))
    }
    grid
}


#' Codes of the Samples of a Layout
#'
#' @param code Well codes.
#'
#' @return Logical vector: `TRUE` for `Xk` and for the temporary `X.k`.
#' @keywords internal
is_sample_code <- function(code) {
    !is.na(code) & grepl('^X[.]?[0-9]+$', code)
}


#' Number of Samples on a Layout
#'
#' @param grid Character matrix of well codes.
#'
#' @return The number of samples (the replicates of a sample count once).
#' @keywords internal
count_samples <- function(grid) {
    length(unique(grid[is_sample_code(grid)]))
}


#' Change the Number of Samples on a Layout
#'
#' Extra samples are removed from the end (the highest numbers, with all their
#' replicates); new samples take the empty wells after the first well of the
#' last sample, then the empty wells before it (see [place_samples()]).
#'
#' @param grid Character matrix of well codes.
#' @param n New number of samples.
#' @param by Filling direction: `"column"` or `"row"`.
#' @param sample_reps Replicates per new sample.
#' @param sample_dir Direction of the replicates: `"horizontal"` or `"vertical"`.
#'
#' @return The edited matrix; an error when the plate has too few empty wells.
#' @keywords internal
resize_samples <- function(grid, n, by = 'column', sample_reps = 1, sample_dir = 'horizontal') {
    grid <- renumber_samples(grid, by)
    k <- count_samples(grid)
    if (n < k) {
        number <- suppressWarnings(as.integer(sub('^X', '', grid)))
        grid[is_sample_code(grid) & number > n] <- NA
    } else if (n > k) {
        order <- fill_order(grid, by)
        code <- grid[order]
        # after the first well of the last sample, so the new replicates line up with the old ones
        first <- is_sample_code(code) & !duplicated(code)
        last <- max(c(0, which(first)))
        placed <- place_samples(grid, n - k, by, sample_reps, sample_dir, from = last + 1, wrap = TRUE)
        if (placed$n < n - k) {
            lin_abort('error.plate_too_small', size = length(grid), n = sum(!is.na(code)) + (n - k) * sample_reps)
        }
        grid <- placed$grid
    }
    renumber_samples(grid, by)
}


#' Shift a Layout by One Column or Row
#'
#' @param grid Character matrix of well codes.
#' @param direction `"left"`, `"right"`, `"up"` or `"down"`.
#'
#' @return The shifted matrix, or `NULL` when a used well would leave the plate.
#' @keywords internal
shift_layout <- function(grid, direction = c('left', 'right', 'up', 'down')) {
    direction <- match.arg(direction)
    edge <- switch(direction, left = grid[, 1], right = grid[, ncol(grid)], up = grid[1, ], down = grid[nrow(grid), ])
    if (any(!is.na(edge))) NULL else shift_grid(grid, direction)
}


#' Shift the Cells of a Grid by One Column or Row
#'
#' @param grid Character matrix.
#' @param direction `"left"`, `"right"`, `"up"` or `"down"`.
#'
#' @return The shifted matrix; what leaves the plate is dropped.
#' @keywords internal
shift_grid <- function(grid, direction) {
    n_row <- nrow(grid)
    n_col <- ncol(grid)
    out <- grid
    out[] <- NA_character_
    switch(direction,
           left = out[, -n_col] <- grid[, -1],
           right = out[, -1] <- grid[, -n_col],
           up = out[-n_row, ] <- grid[-1, ],
           down = out[-1, ] <- grid[-n_row, ])
    out
}


#' Create a Plate Template Workbook
#'
#' Standards (in `n.standard` series, each followed by a blank) and samples are
#' placed on the plate (see [plate_layout_codes()]), or a ready layout is used.
#' The layout can be edited in the workbook before the measurement.
#'
#' @param file Output `.xlsx` path.
#' @param size Plate size: 96 or 384.
#' @param start Highest standard concentration.
#' @param step Dilution step of the standard series.
#' @param n.levels Number of standard levels.
#' @param n.standard Number of standard series.
#' @param n.sample Number of samples.
#' @param sample_reps Replicates per sample.
#' @param by Filling direction: `"column"` or `"row"`.
#' @param standards Position of the standards: `"before"` or `"after"` the samples.
#' @param layout Optional character matrix of well codes of the plate size;
#'   when given, `n.standard`, `n.sample`, `sample_reps`, `sample_dir`, `by` and `standards`
#'   are ignored.
#' @param lang Language of sheet names and instructions.
#' @param sample_dir Direction of the replicates of a sample: `"horizontal"`
#'   (in one row) or `"vertical"` (in one column).
#'
#' @return The path, invisibly.
#' @export
#' @examples
#' path <- tempfile(fileext = '.xlsx')
#' make_plate_template(path, n.sample = 20, lang = 'ru')
make_plate_template <- function(file, size = 96, start = 100, step = 2, n.levels = 7,
                                n.standard = 2, n.sample = 10, sample_reps = 1,
                                by = 'column', standards = 'before', layout = NULL, lang = 'en',
                                sample_dir = 'horizontal') {
    lang <- match_lang(lang)
    std_table <- data.frame(level = paste0('S', seq_len(n.levels)),
                            conc = standard_series(start, step, n.levels))
    if (is.null(layout)) {
        layout <- plate_layout_codes(size, n.levels, n.standard, n.sample, sample_reps,
                                     by = by, standards = standards, sample_dir = sample_dir)
    }
    dims <- plate_dims(size)
    samples <- unique(layout[!is.na(layout) & grepl('^X[0-9]+$', layout)])
    samples <- samples[order(as.integer(sub('^X', '', samples)))]

    wb <- openxlsx::createWorkbook()
    header <- openxlsx::createStyle(textDecoration = 'bold', halign = 'center',
                                    fgFill = '#DDEBF7', border = 'TopBottomLeftRight')
    cell <- openxlsx::createStyle(halign = 'center', border = 'TopBottomLeftRight')

    add_grid <- function(sheet, values) {
        openxlsx::addWorksheet(wb, sheet)
        openxlsx::writeData(wb, sheet, t(as.character(dims$cols)), startCol = 2, startRow = 1,
                            colNames = FALSE)
        openxlsx::writeData(wb, sheet, dims$rows, startCol = 1, startRow = 2, colNames = FALSE)
        if (!is.null(values)) {
            openxlsx::writeData(wb, sheet, as.data.frame(values), startCol = 2, startRow = 2,
                                colNames = FALSE)
        }
        openxlsx::addStyle(wb, sheet, header, rows = 1, cols = seq_len(length(dims$cols) + 1))
        openxlsx::addStyle(wb, sheet, header, rows = seq_along(dims$rows) + 1, cols = 1)
        openxlsx::addStyle(wb, sheet, cell, rows = seq_along(dims$rows) + 1,
                           cols = seq_along(dims$cols) + 1, gridExpand = TRUE)
        openxlsx::setColWidths(wb, sheet, cols = seq_len(length(dims$cols) + 1), widths = 8)
    }
    add_table <- function(sheet, data) {
        openxlsx::addWorksheet(wb, sheet)
        openxlsx::writeData(wb, sheet, data, headerStyle = header)
        openxlsx::setColWidths(wb, sheet, cols = seq_along(data), widths = 14)
    }

    openxlsx::addWorksheet(wb, tr('plate.sheet_instructions', lang))
    help_keys <- paste0('plate.help_', 1:8)
    openxlsx::writeData(wb, tr('plate.sheet_instructions', lang),
                        vapply(help_keys, tr, '', lang = lang), colNames = FALSE)
    openxlsx::setColWidths(wb, tr('plate.sheet_instructions', lang), cols = 1, widths = 120)

    add_grid(tr('plate.sheet_layout', lang), layout)
    add_grid(tr('plate.sheet_od', lang), NULL)
    add_table(tr('plate.sheet_standards', lang), std_table)
    n <- length(samples)
    add_table(tr('plate.sheet_samples', lang),
              data.frame(id = samples, name = rep(NA_character_, n),
                         dilution = rep(1, n), date = rep(NA_character_, n)))
    add_table(tr('plate.sheet_qc', lang), data.frame(id = character(0), conc = numeric(0)))
    openxlsx::activeSheet(wb) <- 3

    openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    invisible(file)
}

# Fill of the plate map of imported data: by well type, dilution, sample and dilution, OD, nominal concentration
# or a user column; colours of the wells, second line of the well, keys for highlighting, legend.
# Key: plate_fill_modes(), plate_fill(). Called by mod_import.R; drawn by plate_map() (plate_map.R).

#' Fill Modes of the Plate Map
#'
#' The ways the wells of the imported plate can be coloured that the data
#' allow: by well type (always), by dilution and by sample and dilution (with
#' dilutions), by OD, by nominal concentration and by each additional column of
#' the user ([sample_columns()] other than `sample.name` and `sample.date`).
#'
#' @param data Validated data.
#' @param lang Language code.
#'
#' @return Named character vector: values are the mode codes (`"type"`,
#'   `"dilution"`, `"sample_dilution"`, `"OD"`, `"conc"`, `"column:<name>"`),
#'   names are their labels.
#' @keywords internal
plate_fill_modes <- function(data, lang = 'en') {
    has <- function(col) col %in% names(data) && any(!is.na(data[[col]]))
    modes <- 'type'
    if (has('dilution')) modes <- c(modes, 'dilution', if (has('sample.name')) 'sample_dilution')
    if (has('OD')) modes <- c(modes, 'OD')
    if (has('conc')) modes <- c(modes, 'conc')
    labels <- vapply(paste0('data.fill_', tolower(modes)), tr, '', lang = lang, USE.NAMES = FALSE)
    user <- Filter(has, setdiff(sample_columns(data), c('sample.name', 'sample.date')))
    stats::setNames(c(modes, if (length(user) > 0) paste0('column:', user)), c(labels, user))
}


#' Fill of the Plate Map
#'
#' Colours of the wells by one variable of the imported data. Sequential
#' scales get darker with the value: dilution and nominal concentration on a
#' log scale (the least diluted sample, the highest calibrator are the
#' darkest), OD on a linear scale from 0 to the highest OD (blanks are almost
#' white). In the mode `"sample_dilution"` the hue is the sample
#' (`sample.name`) and the lightness its dilution on the same scale for all
#' samples. Additional columns are categories. Wells without a value are left
#' white.
#'
#' @param data Validated data.
#' @param mode A mode of [plate_fill_modes()].
#' @param lang Language code.
#'
#' @return A list of vectors along the rows of `data`: `colour` (`NA` without
#'   a value; `NULL` in the mode `"type"`, where the wells keep the colours of
#'   their types), `text` (second line of the well) and `key` (wells with the
#'   same key are highlighted together; `NA`: none); and `legend`, a list of
#'   tags (`NULL` in the mode `"type"`).
#' @keywords internal
plate_fill <- function(data, mode = 'type', lang = 'en') {
    n <- nrow(data)
    col_or_na <- function(col) if (col %in% names(data)) data[[col]] else rep(NA, n)
    od <- suppressWarnings(as.numeric(col_or_na('OD')))
    od_text <- fill_signif(od)
    if (identical(mode, 'type')) {
        return(list(colour = NULL, text = od_text, key = data$type, legend = NULL))
    }
    dilution <- suppressWarnings(as.numeric(col_or_na('dilution')))
    dilution[!is.na(dilution) & dilution <= 0] <- NA
    dilution_text <- plain_numbers(dilution)

    if (mode == 'dilution') {
        t <- fill_log_position(dilution, high_is_dark = FALSE)
        colour <- fill_shade(250, t)
        out <- list(colour = colour, text = dilution_text, key = dilution_text,
                    legend = fill_levels_legend(dilution, colour, dilution_text, lang))
    } else if (mode == 'sample_dilution') {
        name <- as.character(col_or_na('sample.name'))
        name[is.na(dilution)] <- NA
        dilution[is.na(name)] <- NA
        samples <- unique(stats::na.omit(name))
        hue <- fill_hues(length(samples))[match(name, samples)]
        t <- fill_log_position(dilution, high_is_dark = FALSE)
        colour <- fill_shade(hue, t)
        levels <- sort(unique(stats::na.omit(dilution)))
        level_t <- fill_log_position(levels, high_is_dark = FALSE)
        hues <- fill_hues(length(samples))
        out <- list(colour = colour, text = plain_numbers(dilution), key = name,
                    legend = c(lapply(seq_along(samples), function(i) {
                        fill_legend_item(fill_shade(hues[i], 1), samples[i], samples[i])
                    }),
                    list(shiny::span(class = 'legend-label', tr('data.fill_dilution_key', lang))),
                    lapply(seq_along(levels), function(i) {
                        fill_legend_item(fill_shade(NA, level_t[i]), plain_numbers(levels[i]))
                    })))
    } else if (mode == 'OD') {
        top <- max(c(od, 0), na.rm = TRUE)
        t <- if (top > 0) pmin(pmax(od / top, 0), 1) else od * 0
        colour <- fill_od_colour(t)
        out <- list(colour = colour, text = od_text, key = rep(NA_character_, n),
                    legend = list(fill_scale_legend(fill_od_colour(seq(0, 1, length.out = 10)), '0',
                                                    fill_signif(top))))
    } else if (mode == 'conc') {
        conc <- suppressWarnings(as.numeric(col_or_na('conc')))
        conc[!is.na(conc) & conc <= 0] <- NA
        conc_text <- fill_signif(conc)
        t <- fill_log_position(conc, high_is_dark = TRUE)
        colour <- fill_shade(150, t)
        out <- list(colour = colour, text = conc_text, key = conc_text,
                    legend = fill_levels_legend(conc, colour, conc_text, lang))
    } else if (startsWith(mode, 'column:')) {
        value <- as.character(col_or_na(sub('^column:', '', mode)))
        value[!is.na(value) & trimws(value) == ''] <- NA
        levels <- unique(stats::na.omit(value))
        palette <- grDevices::hcl(fill_hues(length(levels)), 35, 85)
        colour <- palette[match(value, levels)]
        out <- list(colour = colour, text = value, key = value,
                    legend = lapply(seq_along(levels), function(i) {
                        fill_legend_item(palette[i], sprintf('%s (%d)', levels[i], sum(value %in% levels[i])),
                                         levels[i])
                    }))
    } else {
        return(plate_fill(data, 'type', lang))
    }
    n_none <- sum(is.na(out$colour) & !is.na(data$type))
    if (n_none > 0) {
        out$legend <- c(out$legend, list(shiny::span(class = 'legend-item well-none',
                                                     sprintf('%s (%d)', tr('data.fill_none', lang), n_none))))
    }
    out
}


#' Helpers of the Plate Map Fill
#'
#' `fill_shade()`: a colour of a sequential scale of hue `hue` (`NA`: grey) at
#' the position `t` in 0..1 (light to dark; dark text stays readable).
#' `fill_od_colour()`: the OD scale, from white. `fill_hues()`: `n` distinct
#' hues, neighbours far apart (golden angle). `fill_log_position()`: positions
#' of positive values on a log scale. `fill_levels_legend()`: one item per
#' value (at most 8), else a scale from the lowest to the highest value.
#' `fill_scale_legend()`: steps of a scale between two labels.
#' `fill_legend_item()`: an item, highlighting the wells of `key`.
#' `fill_signif()`: each number with three significant digits, as the plate map
#' shows OD (`3.1`, not `3.100`).
#'
#' @keywords internal
#' @name plate_fill_helpers
NULL

#' @rdname plate_fill_helpers
fill_signif <- function(x) {
    vapply(x, function(v) if (is.na(v)) NA_character_ else format(signif(v, 3)), '', USE.NAMES = FALSE)
}

#' @rdname plate_fill_helpers
fill_shade <- function(hue, t) {
    hue <- rep_len(hue, length(t))
    out <- grDevices::hcl(ifelse(is.na(hue), 0, hue), ifelse(is.na(hue), 0, 20 + 40 * t), 90 - 32 * t)
    out[is.na(t)] <- NA
    out
}

#' @rdname plate_fill_helpers
fill_od_colour <- function(t) {
    out <- grDevices::hcl(290, 4 + 56 * t, 98 - 40 * t)
    out[is.na(t)] <- NA
    out
}

#' @rdname plate_fill_helpers
fill_hues <- function(n) (15 + 137.508 * (seq_len(n) - 1)) %% 360

#' @rdname plate_fill_helpers
fill_log_position <- function(x, high_is_dark = TRUE) {
    lx <- log(x)
    if (all(is.na(lx))) return(lx)
    range <- range(lx, na.rm = TRUE)
    t <- if (diff(range) > 0) (lx - range[1]) / diff(range) else lx * 0 + 1
    if (high_is_dark) t else 1 - t
}

#' @rdname plate_fill_helpers
fill_levels_legend <- function(x, colour, text, lang) {
    levels <- sort(unique(stats::na.omit(x)))
    first <- match(levels, x)
    if (length(levels) <= 8) {
        return(lapply(first, function(i) {
            fill_legend_item(colour[i], sprintf('%s (%d)', text[i], sum(text %in% text[i])), text[i])
        }))
    }
    # The colours of ten levels spread from the lowest to the highest value
    steps <- colour[first[round(seq(1, length(first), length.out = 10))]]
    lo <- text[first[1]]
    hi <- text[first[length(first)]]
    list(fill_scale_legend(steps, lo, paste0(hi, ' (', tr('data.fill_log', lang), ')')))
}

#' @rdname plate_fill_helpers
fill_scale_legend <- function(colours, low, high) {
    steps <- lapply(colours, function(x) shiny::span(style = paste0('background:', x)))
    shiny::span(class = 'legend-scale', shiny::span(low), shiny::span(class = 'legend-steps', steps), shiny::span(high))
}

#' @rdname plate_fill_helpers
fill_legend_item <- function(colour, label, key = NULL) {
    shiny::span(class = 'legend-item', style = paste0('background:', colour), `data-key` = key, label)
}

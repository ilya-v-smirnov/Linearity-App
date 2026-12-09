# Standard wells usable for fitting: calibration pool, well keys, names of standard levels,
# user exclusions, rules for a signal at or below the background, direction of the curve.
# Key: calibration_pool(), well_keys(), standard_names(), split_standards(), blank_rules(), curve_increasing().
# Called by calculate() (calibration.R) and exclusion_effect() (exclusions.R).

#' Common Set of Calibration Wells
#'
#' The standards after the background subtraction, the exclusions by the user
#' and the rule of the method for a signal at or below the background, before
#' the restrictions of any model. It does not depend on the model chosen, so
#' that the models can be compared (see [compare_models()]) even when the
#' chosen one cannot be fitted.
#'
#' @param data Input data (with or without `.key`, see [well_keys()]).
#' @param nc_value Background value subtracted from all ODs.
#' @param exclude Standard points excluded by the user: a data.frame with
#'   `key` and `reason`, or `NULL`.
#' @param at_blank Rule for a signal at or below the background (see
#'   [blank_rules()]).
#'
#' @return The standard rows with `.key` and the background-subtracted `OD`.
#' @keywords internal
calibration_pool <- function(data, nc_value = 0, exclude = NULL, at_blank = 'range') {
    if (!'.key' %in% names(data)) data$.key <- well_keys(data)
    data <- subtract_nc(data, nc_value)
    pool <- split_standards(data[data$type %in% 'standard', , drop = FALSE], log_scale = FALSE, exclude,
                            at_blank)$used
    pool$.od_raw <- NULL
    rownames(pool) <- NULL
    pool
}


#' Keys of Wells
#'
#' Well names when available, otherwise spreadsheet rows (`"row 5"`).
#' Used to identify standard points excluded by the user.
#'
#' @param data Input data.
#'
#' @return Character vector.
#' @export
well_keys <- function(data) {
    keys <- paste('row', seq_len(nrow(data)) + 1)
    if ('well' %in% names(data)) {
        has_well <- !is.na(data$well)
        keys[has_well] <- as.character(data$well[has_well])
    }
    keys
}


#' IDs of the Standard Levels of the Plate Plan
#'
#' The standard levels of the plan are named `S1`, `S2`, ... from the highest
#' to the lowest concentration. The map is made from every standard well of
#' the plan, whether it has an OD, is excluded or is in the fit, so that a
#' level keeps its ID in every table, plot and message when other levels
#' are lost.
#'
#' @param conc Nominal concentrations of all standard wells of the plan (`NA`
#'   are ignored).
#'
#' @return A data.frame with `conc` (each level once, from the highest) and
#'   `id`.
#' @keywords internal
standard_level_map <- function(conc) {
    levels <- sort(unique(conc[!is.na(conc)]), decreasing = TRUE)
    data.frame(conc = levels, id = paste0('S', seq_along(levels)))
}


#' Names of Standard Levels
#'
#' The IDs of [standard_level_map()].
#'
#' @param conc Concentrations of the standards to name.
#' @param levels Concentrations of all standard wells of the plan, or the
#'   output of [standard_level_map()].
#'
#' @return Character vector.
#' @keywords internal
standard_names <- function(conc, levels = conc) {
    if (length(conc) == 0) return(character(0))
    map <- if (is.data.frame(levels)) levels else standard_level_map(levels)
    map$id[match(conc, map$conc)]
}


#' Select Standard Wells Usable for Fitting
#'
#' Standards with a missing OD, a non-positive OD after background
#' subtraction (on log scales, or with the rule `"exclude"`, see
#' [blank_rules()]), or excluded by the user are not used for fitting.
#'
#' @param standard_data Background-subtracted standard rows with `.key`.
#' @param log_scale Logical; `TRUE` if the model is fitted on log10 scales.
#' @param exclude Data.frame with columns `key` and `reason`, or `NULL`.
#' @param at_blank Rule for a signal at or below the background (see
#'   [blank_rules()]).
#'
#' @return A list with `used` and `excluded` data.frames; `excluded` has a
#'   `reason` column with flag codes and a `comment` column with the user's reason.
#' @keywords internal
split_standards <- function(standard_data, log_scale = TRUE, exclude = NULL, at_blank = 'range') {
    reason <- rep(NA_character_, nrow(standard_data))
    comment <- rep(NA_character_, nrow(standard_data))
    if (!is.null(exclude) && nrow(exclude) > 0) {
        idx <- match(standard_data$.key, exclude$key)
        manual <- !is.na(idx)
        reason[manual] <- FLAGS$excluded
        comment[manual] <- as.character(exclude$reason[idx[manual]])
    }
    if (!blank_usable(log_scale, at_blank)) {
        reason[is.na(reason) & !is.na(standard_data$OD) & standard_data$OD <= 0] <- FLAGS$od_le_nc
    }
    reason[is.na(standard_data$OD)] <- FLAGS$missing

    excluded <- standard_data[!is.na(reason), , drop = FALSE]
    excluded$reason <- reason[!is.na(reason)]
    excluded$comment <- comment[!is.na(reason)]
    list(used = standard_data[is.na(reason), , drop = FALSE],
         excluded = excluded)
}


#' Rules for a Signal at or Below the Background
#'
#' How a well whose background-subtracted OD is zero or negative is treated
#' by the models fitted on the original OD scale (on log10 scales such a
#' well has no inverse in any case). The same rule applies to the
#' calibrators and to the quality controls and samples:
#'
#' * `"range"`: like any other OD, through the inverse of the curve and the
#'   calibration range;
#' * `"exclude"`: not reportable; calibrators with such an OD are left out of
#'   the fit (flag `"OD <= blank"`), quality controls and samples get the
#'   flag `"OD <= blank"` and no concentration.
#'
#' @return Character vector of rule codes.
#' @export
blank_rules <- function() c('range', 'exclude')


#' Is a Signal at or Below the Background Usable?
#'
#' @param log_scale Logical; `TRUE` if the model is fitted on log10 scales.
#' @param at_blank Rule for such a signal (see [blank_rules()]).
#'
#' @return `TRUE` if a well with OD <= 0 is inverted like any other.
#' @keywords internal
blank_usable <- function(log_scale, at_blank = 'range') !isTRUE(log_scale) && identical(at_blank, 'range')


#' Does the Curve Increase With the Concentration?
#'
#' Compares the curve at the ends of its working interval (see
#' [working_interval()]).
#'
#' @param fit A `lin_fit` object.
#'
#' @return `TRUE` or `FALSE`; `NA` if the curve cannot be evaluated.
#' @keywords internal
curve_increasing <- function(fit) {
    y <- curve_fun(fit, working_interval(fit))
    if (any(!is.finite(y))) return(NA)
    y[2] > y[1]
}

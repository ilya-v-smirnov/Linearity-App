# Background (blank) correction, core logic: background roles, background value, blank wells
# against the lowest calibrator, per-plate summary and subtraction from the signals.
# Key: background_roles(), background_value(), blank_scatter(), background_summary(), subtract_nc().
# Called by calculate() (calibration.R); display and plots: background_ui.R.

#' Roles of Background Wells
#'
#' * `blank`: wash-buffer blank (plate codes `B`, `BLANK`);
#' * `chromogen_blank`: chromogen blank (plate code `CB`);
#' * `blank_sample`: blank sample, matrix without analyte (plate code `BS`);
#' * `zero`: zero calibrator (plate codes `Z`, `ZERO`, `S0`);
#' * `NC`: negative control (plate code `NC`).
#'
#' The roles are kept apart: the wells subtracted as background are chosen
#' explicitly (see [calculate()], argument `background`), and roles are
#' combined only when the method says so. None of them is a calibrator of the
#' fit. By default only the wash-buffer blank, the zero calibrator or the
#' negative control is subtracted (see [default_background()]).
#'
#' @return Character vector of well types.
#' @export
background_roles <- function() c('blank', 'chromogen_blank', 'blank_sample', 'zero', 'NC')


#' Wells of a Background Role
#'
#' @param type Vector of well types.
#'
#' @return Logical vector: `TRUE` for the wells of a background role (see
#'   [background_roles()]).
#' @keywords internal
is_background <- function(type) {
    type %in% background_roles()
}


#' Default Background Roles
#'
#' The wash-buffer blanks; without them the zero calibrators. Negative
#' controls are used by default only when the plate has neither (files of
#' earlier versions, where `NC` meant the blank). The chromogen blanks and
#' the blank samples are subtracted only when chosen.
#'
#' @param type Vector of well types.
#'
#' @return A role (see [background_roles()]), or `character(0)` without
#'   background wells.
#' @export
default_background <- function(type) {
    for (role in c('blank', 'zero', 'NC')) {
        if (any(type %in% role)) return(role)
    }
    character(0)
}


#' Estimate the Background Value
#'
#' The background is the arithmetic mean of the background ODs, whatever
#' their sign (the same rule for every plate).
#'
#' @param od Numeric vector of background ODs.
#'
#' @return A list with `value` and `notes` (list of `lin_message`).
#' @keywords internal
background_value <- function(od) {
    od <- od[!is.na(od)]
    if (length(od) == 0) {
        lin_abort('error.no_nc')
    }
    list(value = mean(od), notes = list())
}


#' Background Wells Against the Lowest Calibrator
#'
#' Observed values: the range of the background wells used (maximum minus
#' minimum OD, with two wells or more) and the net signal of the lowest
#' standard level by concentration (its mean OD as measured minus the value
#' subtracted). The lowest level is not taken for a validated LLOQ.
#'
#' Two findings, only for a calibration whose signal increases with the
#' concentration (judged from the standards as measured: the mean OD of the
#' highest level above that of the lowest one), where the comparison makes
#' sense; on a decreasing calibration (e.g. a competitive ELISA) the lowest
#' concentration gives the highest signal and nothing is concluded:
#'
#' * `"signal_at_background"`: the net signal of the lowest calibrator is
#'   zero or negative (with any number of background wells);
#' * `"range_exceeds_signal"`: the net signal is positive, but the range of
#'   the background wells exceeds it.
#'
#' @param od ODs of the background wells used.
#' @param value Value subtracted.
#' @param standards All standard wells of the plan as measured, with `conc`
#'   and `OD` (`NA` where it is missing: the IDs of the levels come from all
#'   of them).
#'
#' @return A list with `range` (`NA` with a single well), `conc` and `level`
#'   (concentration and name of the lowest standard level, see
#'   [standard_names()]), `signal`, `direction` (`"increasing"`,
#'   `"decreasing"`, or `NA` with a single level or equal means), `reason`
#'   (one of the findings above, `NULL` for none) and `warn` (a finding);
#'   `NULL` without background wells or without standards.
#' @keywords internal
blank_scatter <- function(od, value, standards) {
    # The IDs of the levels come from the whole plan, before the wells without an OD are left out
    level_map <- standard_level_map(standards$conc)
    standards <- standards[!is.na(standards$conc) & !is.na(standards$OD), , drop = FALSE]
    if (length(od) == 0 || nrow(standards) == 0) return(NULL)
    lowest <- min(standards$conc)
    highest <- max(standards$conc)
    low_od <- mean(standards$OD[standards$conc == lowest])
    high_od <- mean(standards$OD[standards$conc == highest])
    direction <- if (highest == lowest || high_od == low_od) NA_character_ else
        if (high_od > low_od) 'increasing' else 'decreasing'
    signal <- low_od - value
    spread <- if (length(od) >= 2) max(od) - min(od) else NA_real_
    reason <- NULL
    if (identical(direction, 'increasing')) {
        if (signal <= 0) {
            reason <- 'signal_at_background'
        } else if (!is.na(spread) && spread > signal) {
            reason <- 'range_exceeds_signal'
        }
    }
    list(range = spread, conc = lowest, level = standard_names(lowest, level_map), signal = signal,
         direction = direction, reason = reason, warn = !is.null(reason))
}


#' Background Correction of a Plate
#'
#' @param data A data.frame with columns `type`, `OD` and optionally `.key`
#'   (well IDs, see [well_keys()]).
#' @param roles Roles of the wells subtracted as background (see
#'   [background_roles()]); `character(0)` subtracts nothing.
#' @param exclude Background wells excluded by the user: a data.frame with
#'   `key` and `reason`, or `NULL`.
#' @param subtract Whether background subtraction was chosen. `FALSE` (the
#'   default without roles) is the explicit choice of no subtraction; `TRUE`
#'   without roles means that subtraction was chosen but no role ticked.
#'
#' @return A list with `roles`, `keys` and `od` (the wells used), `n`,
#'   `n_roles` (wells of the chosen roles, used or not), `mean`, `sd` (`NA`
#'   with fewer than two wells), `status` (`"ok"`: the background is the mean
#'   of the wells used; `"none"`: no subtraction was chosen; `"unavailable"`:
#'   subtraction was chosen, but no well is usable or no role is ticked),
#'   `empty` (`TRUE` when `status` is `"unavailable"`), `value` (the value
#'   subtracted: the mean; 0 otherwise), `unused` (a named vector with
#'   the number of wells of the roles left out), `wells` (all wells of the background roles:
#'   `role`, `key`, `OD`, `used`, `excluded`, `reason`) and `scatter` (see
#'   [blank_scatter()]).
#' @keywords internal
background_summary <- function(data, roles, exclude = NULL, subtract = length(roles) > 0) {
    bad <- setdiff(roles, background_roles())
    if (length(bad) > 0) lin_abort('error.background_role', roles = bad, choices = background_roles())
    keys <- if ('.key' %in% names(data)) data$.key else well_keys(data)
    all <- is_background(data$type)
    reason <- rep(NA_character_, nrow(data))
    if (!is.null(exclude) && nrow(exclude) > 0) {
        idx <- match(keys, exclude$key)
        reason[all & !is.na(idx)] <- as.character(exclude$reason[idx[all & !is.na(idx)]])
    }
    excluded <- !is.na(reason)
    in_roles <- data$type %in% roles
    used <- in_roles & !is.na(data$OD) & !excluded
    od <- data$OD[used]
    status <- if (!isTRUE(subtract)) 'none' else if (length(od) == 0) 'unavailable' else 'ok'
    if (status == 'none') {
        used[] <- FALSE
        od <- numeric(0)
    }
    empty <- status == 'unavailable'
    value <- if (status == 'ok') background_value(od)$value else 0
    others <- setdiff(background_roles(), roles)
    unused <- vapply(others, function(r) sum(data$type %in% r), 0)
    wells <- data.frame(role = data$type[all], key = keys[all], OD = data$OD[all], used = used[all],
                        excluded = excluded[all], reason = reason[all])
    list(roles = roles, keys = keys[used], od = od, n = length(od), n_roles = sum(in_roles), status = status,
         empty = empty,
         mean = if (length(od) > 0) mean(od) else NA_real_,
         sd = if (length(od) >= 2) stats::sd(od) else NA_real_,
         value = value, unused = unused[unused > 0], wells = wells,
         scatter = blank_scatter(od, value, data[data$type %in% 'standard', c('conc', 'OD'), drop = FALSE]))
}


#' Subtract Background Values
#'
#' @param data A data.frame with columns `type` and `OD`.
#' @param nc_value Background value; if `NULL`, the mean of the wells of the
#'   default role (see [default_background()]).
#'
#' @return A data.frame without background rows (all roles), with
#'   background-subtracted `OD`.
#' @keywords internal
subtract_nc <- function(data, nc_value = NULL) {
    if (is.null(nc_value)) {
        nc_value <- background_summary(data, default_background(data$type))$value
    }
    out <- data[!is_background(data$type), , drop = FALSE]
    out$OD <- out$OD - nc_value
    out
}

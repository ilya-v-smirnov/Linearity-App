# Main calculation: calculate() subtracts the background (background.R), selects standards (standards.R),
# fits the curve (fit_curve(), models.R), back-calculates samples and QC, flags wells (well_flags.R)
# and assesses the run (assess_run(), quality.R). Also: is_monotonic(), get_coef_ci(), drop_empty_columns().
# Called by mod_curve_server() (mod_curve.R); output is the 'result' list used by every later step.

#' Check Monotonicity of the Calibration Curve
#'
#' Only the quadratic models can turn within the working interval (the
#' monotonic interval set by the user or the standard range, see
#' [working_interval()]); for the log-log quadratic the vertex is found on
#' the log10 scale of the concentration.
#'
#' @param fit A `lin_fit` object.
#'
#' @return `TRUE` unless the vertex lies strictly inside the working interval.
#' @keywords internal
is_monotonic <- function(fit) {
    vertex <- quad_vertex(fit)
    is.null(vertex) || vertex$side != 'inside'
}


#' Extract Coefficients and Confidence Intervals
#'
#' @param fit A fitted calibration (`lin_fit`, see [fit_curve()]).
#' @param round_fun Optional rounding function (e.g. `signif`).
#' @param round_par Optional rounding parameter.
#'
#' @return A data.frame with columns `coef`, `est`, `ci.lower`, `ci.upper`;
#'   for a 5PL the last row `C50` is the concentration at the midpoint of the
#'   response, which `c` is not (see [coef_table_fit()]).
#' @export
get_coef_ci <- function(fit, round_fun = NULL, round_par = NULL) {
    if (!inherits(fit, 'lin_fit')) {
        stop('Unsupported model object', call. = FALSE)
    }
    tab <- coef_table_fit(fit)
    rownames(tab) <- NULL
    if (!is.null(round_fun) && !is.null(round_par)) {
        num <- c('est', 'ci.lower', 'ci.upper')
        tab[num] <- lapply(tab[num], round_fun, round_par)
    }
    tab
}


#' Calculate Sample Concentrations
#'
#' Subtracts the background, fits the calibration curve OD = f(conc) on the
#' standards, inverts the curve for samples and quality controls and
#' multiplies the result by the dilution factor. Samples outside the
#' calibration range are flagged and receive `NA` in `conc`; with `explore`,
#' `conc.est` holds every value of the wells, exploratory ones included (see
#' [well_values()]).
#'
#' @param data Validated input data (see [check_assay()]).
#' @param model Model code (see [calibration_models()]).
#' @param linear For LRM and QRM: fit on untransformed values instead of
#'   log10 scales (as LIN and QUAD).
#' @param weights Weighting code (see [weighting_schemes()]).
#' @param exclude Standard points excluded by the user: a data.frame with
#'   columns `key` (see [well_keys()]) and `reason`.
#' @param level Confidence level of the concentration intervals.
#' @param criteria Acceptance criteria (see [qc_criteria()]).
#' @param extrapolate Samples outside the quantification range that still get
#'   an exploratory value in `conc.est`: any of `"below"` (under the LLOQ) and
#'   `"above"` (over the ULOQ). Their flags are kept and they do not enter the
#'   sample result. With a limit of detection the extrapolation below stops at
#'   it.
#' @param explore Whether the exploratory values are calculated. Without it
#'   the result has no `conc.est`, the intervals belong only to the values in
#'   `conc`, and `extrapolate`, `lod` and `substitution` are ignored.
#' @param lod Limit of detection of the samples (see [detection_limit()]),
#'   used only by the substitutions from it (`"lod_sqrt2"`, `"lod_half"`): a
#'   positive concentration in the well (a LOD known for the method),
#'   `"blank"` for the experimental LOD of the run (3 SD of at least three
#'   background wells), or `NULL` for none. When it cannot be used the
#'   result has a note and no LOD.
#' @param substitution Values of the non-detects (see
#'   [substitution_methods()]): `"none"`; `"fixed"` (`fixed_value`), given
#'   to the wells with OD at or below the blank; `"lod_sqrt2"` or
#'   `"lod_half"`, given to the wells whose signal lies below that of the LOD
#'   (their concentration would be below the LOD), the extrapolation below
#'   then stopping at the LOD. The value, a concentration in the well, is
#'   multiplied by the dilution factor and marked `"Substituted"`; the flag
#'   is kept and the value does not enter the sample result. Only for a curve
#'   that increases with the concentration: on a decreasing curve a weak
#'   signal means a high concentration, the option is then ignored with a
#'   note. A value that is not below the lowest calibrator of the range, or
#'   not below every extrapolated value (in the well), gets a note.
#' @param fixed_value The concentration in the well of the substitution
#'   `"fixed"`: a number of 0 or more.
#' @param at_blank Rule for a signal at or below the background on the
#'   original OD scale, applied alike to the calibrators, quality controls and
#'   samples (see [blank_rules()]): `"range"` (the default) inverts it like
#'   any other OD, `"exclude"` makes it not reportable. Ignored on log10
#'   scales, where such a signal has no inverse.
#' @param exclude_background Background wells excluded by the user: a
#'   data.frame with columns `key` and `reason`.
#' @param background Roles of the wells subtracted as background (see
#'   [background_roles()]); `NULL` for the default role of the plate (see
#'   [default_background()]); `character(0)` subtracts nothing.
#' @param subtract_background Whether background subtraction was chosen;
#'   `NULL` for `TRUE` when `background` has roles. `FALSE` (or no roles) is
#'   the explicit choice of no subtraction. When subtraction was chosen but no
#'   well of the roles is usable (all excluded or without OD, or no role
#'   ticked), the background is unavailable: the run is not accepted, samples
#'   and quality controls get no concentration (flag `"Background
#'   unavailable"`), while the curve is fitted on the OD as measured for
#'   inspection.
#' @param interval For the quadratic models: the monotonic interval of
#'   concentrations (lower and upper bound) set by the user, or `NULL` for the
#'   range of the standards. The curve is inverted on the branch of the
#'   parabola that holds the interval, and the quantification range is limited
#'   to it. If the vertex of the parabola lies inside the interval, the
#'   concentrations are ambiguous and are not calculated (see [quad_vertex()]).
#'   Ignored for the other models.
#'
#' @return A list with components:
#'   * `model_direct`, `fit`: the fitted calibration (`lin_fit`, see [fit_curve()]);
#'   * `model`, `linear_scale`, `weights`, `interval`: settings;
#'   * `monotonic`: `FALSE` if a quadratic curve turns inside its working
#'     interval (the concentrations are then not calculated);
#'   * `nc_value`: background value subtracted from all ODs;
#'   * `background`: the background correction (see [background_summary()]);
#'   * `standard_data`: standards used in the fit (with `.key`; `OD` corrected,
#'     `OD.raw` as measured);
#'   * `calibration_pool`: common set of calibration wells (with `.key`):
#'     background-subtracted standards with an OD, without those excluded by
#'     the user, before the restrictions of the model (see [compare_models()]);
#'   * `excluded_standards`: standards not used in the fit with a `reason`;
#'   * `exclusions`: standards excluded by the user (`standard`: level name,
#'     see [standard_names()]; `key`: position; `conc`, `OD`, `reason`);
#'   * `original_fit`: with exclusions, the calibration fitted on all standards
#'     (`NULL` without exclusions or if it cannot be fitted);
#'   * `exclusion_effect`: comparison of the original and the refitted
#'     calibration (see [exclusion_effect()]; `NULL` without `original_fit`);
#'   * `calibration_range`: quantification range (LLOQ, ULOQ) used for the flags;
#'   * `standard_range`: range of all standard concentrations used in the fit;
#'   * `quality`: quality assessment of the run (see [assess_run()]);
#'   * `back_calc`: back-calculated standards (see [back_calculate()]);
#'   * `lack_of_fit`: lack-of-fit test (see [lack_of_fit()]);
#'   * `notes`: warnings as a list of messages (see [message_text()]);
#'   * `result`: sample results with `OD` as measured (before the blank is
#'     subtracted), `OD.corrected` (after it), `conc` (dilution-corrected,
#'     within the accepted range), `conc.est` (every value of the well, for
#'     exploration, see [well_values()]; only with `explore`), its confidence
#'     interval `conc.lower`, `conc.upper` (`NA` when too wide to inform, see
#'     [wide_interval()]),
#'     `flag` (the Range status, see [FLAGS]), `value.source` (see
#'     [value_sources()]), `included` (used in the sample result under the
#'     default replicate groups, see [included_wells()]) and, when some wells
#'     have a signal at or below the background, `OD.le.blank` (logical; see
#'     [classify_wells()]);
#'   * `qc`: quality controls with the nominal concentration, OD as measured,
#'     the measured concentration, recovery (%), flag and `OD.le.blank` as for
#'     the samples (`NULL` if there are no QC wells);
#'   * `explore`: whether the exploratory values are calculated;
#'     `extrapolate`: the extrapolations applied; `lod`: the
#'     limit of detection asked for (see [detection_limit()]; `NULL` without
#'     one or without `explore`), used only when its `status` is `"ok"`;
#'     `substitution`: the substitution applied (`method`, see
#'     [substitution_methods()], and `value`, the concentration in the well;
#'     `NA` for `"none"`);
#'   * `at_blank`: the rule for a signal at or below the background (see
#'     [blank_rules()]); `increasing`: whether the curve increases with the
#'     concentration (see [curve_increasing()]);
#'   * `standard_keys`: the keys of all standard wells in the order of the plate;
#'   * `standard_levels`: the IDs of the standard levels of the plan (see
#'     [standard_level_map()]), used by every table, plot and message.
#'
#' The background is the arithmetic mean of the wells of the chosen roles
#' (argument `background`): the blanks, the zero calibrator and the
#' negative control are kept apart. Columns `well` and `id` are kept in the results
#' when they contain values.
#'
#' Optical densities, concentrations and recoveries are kept at full
#' precision, so that the rounding chosen for display cannot change the
#' assessment of the quality controls and the samples; the tables only show
#' them rounded (see [value_formats()]), and the text of the report rounds them
#' (see [round_result()]).
#' @export
#' @examples
#' path <- system.file('extdata', 'bca_plate.xlsx', package = 'LinearityApp')
#' data <- check_assay(read_assay(path))
#' res <- calculate(data, '4PL', weights = '1/y2')
#' head(res$result)
#' message_text(res$notes, 'en')
calculate <- function(data, model = 'LRM', linear = FALSE, weights = 'none', exclude = NULL,
                      level = 0.95, criteria = qc_criteria(),
                      extrapolate = character(0), interval = NULL, background = NULL,
                      exclude_background = NULL, subtract_background = NULL, at_blank = 'range',
                      explore = TRUE, lod = NULL, substitution = 'none', fixed_value = 0) {
    if (length(model) != 1 || !model %in% calibration_models()) {
        lin_abort('error.unknown_model', model = model, choices = calibration_models())
    }
    if (length(at_blank) != 1 || !at_blank %in% blank_rules()) {
        lin_abort('error.blank_rule', rule = at_blank, choices = blank_rules())
    }
    if (length(substitution) != 1 || !substitution %in% substitution_methods()) {
        lin_abort('error.substitution', method = substitution, choices = substitution_methods())
    }
    if (!is.null(lod) && !identical(lod, 'blank') &&
        !(is.numeric(lod) && length(lod) == 1 && is.finite(lod) && lod > 0)) {
        lin_abort('error.lod')
    }
    if (substitution == 'fixed' && !(is.numeric(fixed_value) && length(fixed_value) == 1 &&
                                     is.finite(fixed_value) && fixed_value >= 0)) {
        lin_abort('error.fixed_value')
    }
    if (!isTRUE(explore)) {
        extrapolate <- character(0)
        substitution <- 'none'
    }
    # The LOD serves only the values from it: a fixed value is given to the wells at the background
    if (!substitution %in% c('lod_sqrt2', 'lod_half')) lod <- NULL
    data$.key <- well_keys(data)

    # Background subtraction; the results show the OD as measured and corrected
    defaulted <- is.null(background)
    if (defaulted) background <- default_background(data$type)
    subtract <- if (is.null(subtract_background)) length(background) > 0 else isTRUE(subtract_background)
    if (!subtract) background <- character(0)
    bg <- background_summary(data, background, exclude_background, subtract)
    # An unavailable background is a reason of the verdict (see assess_run()), not a note
    notes <- list()
    if (bg$status == 'none') {
        no_wells <- defaulted && !any(is_background(data$type))
        # Background wells subtracted only when chosen (chromogen blank, blank sample), no choice made
        optional <- defaulted && is.null(subtract_background) && !no_wells &&
            length(default_background(data$type)) == 0
        notes <- c(notes, list(if (optional) {
            lin_message('note.background_optional')
        } else {
            lin_message(if (no_wells) 'note.no_background_wells' else 'note.no_background')
        }))
    } else if (bg$status == 'ok' && defaulted && identical(background, 'NC')) {
        notes <- c(notes, list(lin_message('note.background_nc_legacy', n = bg$n)))
    }
    if (isTRUE(bg$scatter$warn)) notes <- c(notes, list(background_scatter_message(bg)))
    # Common set of calibration wells for the comparison of models (the same in the app)
    pool <- calibration_pool(data, bg$value, exclude, at_blank)
    data$.od_raw <- data$OD
    data <- subtract_nc(data, bg$value)

    # Standards used for fitting
    log_scale <- model_log_scale(model, linear)
    std <- split_standards(data[data$type == 'standard', , drop = FALSE], log_scale, exclude, at_blank)
    standard_data <- std$used
    # Points excluded by the user are listed in `exclusions`; warn about the others
    automatic <- std$excluded$reason[std$excluded$reason != FLAGS$excluded]
    if (length(automatic) > 0) {
        notes <- c(notes, list(lin_message('note.standards_excluded',
                                           n = length(automatic),
                                           details = flag_counts(automatic))))
    }
    min_levels <- n_params(model) + 1
    n_levels <- length(unique(standard_data$conc))
    if (n_levels < min_levels) {
        lin_abort('error.too_few_levels', min = min_levels, found = n_levels)
    }

    # Fit OD = f(conc)
    fit <- fit_curve(standard_data, model, linear, weights)
    notes <- c(notes, fit$notes)
    if (poly_degree(model) == 2 && !is.null(interval)) {
        ok <- is.numeric(interval) && length(interval) == 2 && all(is.finite(interval)) && all(interval > 0) &&
            interval[1] < interval[2] && interval[1] < fit$conc_range[2] && interval[2] > fit$conc_range[1]
        if (!ok) lin_abort('error.interval', lo = signif(fit$conc_range[1], 3), hi = signif(fit$conc_range[2], 3))
        fit$interval <- as.numeric(interval)
        notes <- c(notes, list(lin_message('note.interval', lo = signif(interval[1], 3), hi = signif(interval[2], 3))))
    }
    monotonic <- is_monotonic(fit)

    # Quantification range: accepted standard levels
    # All levels of the run count, also those without points in the fit
    # Every standard well with the reason why it is not in the fit, for the rule of a lost replicate
    std_wells <- data[data$type == 'standard', c('conc', 'OD', '.key'), drop = FALSE]
    names(std_wells)[3] <- 'key'
    idx <- match(std_wells$key, std$excluded$.key)
    codes <- c(stats::setNames('excluded', FLAGS$excluded), stats::setNames('missing', FLAGS$missing),
               stats::setNames('od_le_blank', FLAGS$od_le_nc))
    std_wells$lost <- unname(codes[std$excluded$reason[idx]])
    std_wells$comment <- std$excluded$comment[idx]
    standards <- assess_standards(fit, criteria, wells = std_wells)
    calibration <- calibration_acceptance(standards, criteria)
    # A fit narrower than the plate plan: say which limits its new ends keep
    edge_rule <- if (is.null(criteria$edge_levels)) 'plan' else criteria$edge_levels
    for (i in which(standards$role == 'inner' & standards$position %in% c('lowest', 'highest'))) {
        notes <- c(notes, list(lin_message(paste0('note.edge_', edge_rule, '_', standards$position[i]),
                                           conc = signif(standards$conc[i], 3), bias = standards$bias.limit[i],
                                           cv = standards$cv.limit[i])))
    }
    # The IDs of the standard levels, once, from the whole plan of the plate
    level_map <- standard_level_map(data$conc[data$type == 'standard'])
    # Levels whose fitted wells are not all back-calculated
    # A curve that turns inside the interval has one warning of its own (below)
    for (i in which(standards$status == 'incomplete' & monotonic)) {
        lost <- standards$failed[[i]]
        wells <- lapply(seq_len(nrow(lost)), function(k) {
            lin_message('backcalc.well', well = lost$key[k], reason = lin_message(paste0('backcalc.', lost$reason[k])))
        })
        notes <- c(notes, list(lin_message('note.incomplete_backcalc',
                                           level = standard_names(standards$conc[i], level_map),
                                           conc = signif(standards$conc[i], 3), n = standards$n.calc[i],
                                           total = standards$n[i], wells = wells)))
    }
    conc_range <- fit$conc_range
    if (criteria$range == 'accepted') {
        if (is.na(calibration$lloq)) {
            notes <- c(notes, list(lin_message('note.no_accepted_standards')))
        } else if (calibration$lloq > conc_range[1] || calibration$uloq < conc_range[2]) {
            conc_range <- c(calibration$lloq, calibration$uloq)
            # A rejected calibration has no quantification range (see below)
            if (calibration$accepted) {
                notes <- c(notes, list(lin_message('note.range_narrowed', lloq = signif(conc_range[1], 3),
                                                   uloq = signif(conc_range[2], 3))))
            }
        }
    }
    if (!is.null(fit$interval)) {
        conc_range <- c(max(conc_range[1], fit$interval[1]), min(conc_range[2], fit$interval[2]))
    }
    # The concentrations of a rejected calibration are kept for inspection, not for reporting
    if (!calibration$accepted) {
        notes <- c(notes, list(lin_message('note.not_reportable', lloq = signif(conc_range[1], 3),
                                           uloq = signif(conc_range[2], 3))))
    }
    if (!monotonic) {
        x_lim <- working_interval(fit)
        notes <- c(notes, list(lin_message('note.not_monotonic', vertex = signif(quad_vertex(fit)$conc, 3),
                                           lo = signif(x_lim[1], 3), hi = signif(x_lim[2], 3))))
    }
    lof <- lack_of_fit(fit)
    if (!is.na(lof$p) && lof$p < 0.05) {
        notes <- c(notes, list(lin_message('note.lack_of_fit', p = signif(lof$p, 2))))
    }

    # Values below the detection only where a weak signal means a low concentration
    increasing <- curve_increasing(fit)
    lod_info <- if (!is.null(lod)) detection_limit(fit, lod, bg, conc_range[1], increasing)
    lod_ok <- !is.null(lod_info) && lod_info$status == 'ok'
    if (!is.null(lod_info) && !lod_ok && !bg$empty) {
        notes <- c(notes, list(lin_message(paste0('note.lod_', lod_info$status), lod = signif(lod_info$value, 3),
                                           lloq = signif(conc_range[1], 3), n = lod_info$n)))
    }
    if (substitution != 'none' && !isTRUE(increasing)) {
        notes <- c(notes, list(lin_message('note.substitution_decreasing')))
        substitution <- 'none'
    }
    if (substitution %in% c('lod_sqrt2', 'lod_half') && !lod_ok) {
        notes <- c(notes, list(lin_message('note.substitution_no_lod')))
        substitution <- 'none'
    }
    substitute <- switch(substitution, none = NULL, fixed = fixed_value,
                         lod_sqrt2 = lod_info$value / sqrt(2), lod_half = lod_info$value / 2)

    # Samples and QC: inverse prediction, then the signal, the inverse and the range
    # (classify_wells()) give the flag, as for the calibrators; dilution correction
    quantify <- function(rows, extrapolate = character(0), substitute = NULL, accepted = TRUE, lod_od = NULL) {
        rows$dilution[is.na(rows$dilution)] <- 1
        pred <- inverse_predict_ci(fit, rows$OD, level)
        wide <- wide_interval(pred$lower, pred$upper, fit$x)
        pred$lower[wide] <- pred$upper[wide] <- NA_real_
        cls <- classify_wells(fit, rows$OD, pred$conc, conc_range, at_blank)
        below_lod <- if (!is.null(lod_od)) !is.na(rows$OD) & rows$OD < lod_od
        # Full precision: the statuses of the QC and the samples are assessed on it, the tables
        # round only what they show (see round_result())
        values <- well_values(pred$conc * rows$dilution, pred$lower * rows$dilution, pred$upper * rows$dilution,
                              cls$flag, cls$at.blank, extrapolate, substitute, accepted, below_lod, rows$dilution)
        # The substituted value must lie below the range and below every extrapolated value; compared in
        # the well (before the dilution), where the signal sets the order
        if (!is.null(substitute) && !bg$empty && any(values$value.source == value_sources()$substituted)) {
            if (!is.na(conc_range[1]) && substitute >= conc_range[1]) {
                notes <<- c(notes, list(lin_message('note.substitution_lloq', value = signif(substitute, 3),
                                                    lloq = signif(conc_range[1], 3))))
            }
            extrapolated <- which(values$value.source == value_sources()$extrapolated & !is.na(pred$conc))
            if (length(extrapolated) > 0) {
                i <- extrapolated[which.min(pred$conc[extrapolated])]
                if (substitute >= pred$conc[i]) {
                    well <- if ('well' %in% names(rows) && !is.na(rows$well[i])) rows$well[i] else rows$.key[i]
                    notes <<- c(notes, list(lin_message('note.substitution_order', value = signif(substitute, 3),
                                                        lowest = signif(pred$conc[i], 3), well = well)))
                }
            }
        }
        rows$conc <- values$conc
        rows$conc.est <- values$conc.est
        rows$conc.lower <- values$conc.lower
        rows$conc.upper <- values$conc.upper
        rows$value.source <- values$value.source
        rows$.wide <- wide & values$value.source != value_sources()$substituted
        flag <- values$flag
        at_blank_well <- cls$at.blank
        # The background chosen is unavailable: no concentration from the OD as measured
        if (bg$empty) {
            rows$conc <- rows$conc.est <- rows$conc.lower <- rows$conc.upper <- rep(NA_real_, nrow(rows))
            rows$value.source <- rep(value_sources()$none, nrow(rows))
            flag <- rep(FLAGS$no_background, nrow(rows))
            at_blank_well <- rep(NA, nrow(rows))
        }
        # Full precision, as the flag was assessed on it: the tables only show them rounded (see value_formats())
        corrected <- rows$OD
        rows$OD <- rows$.od_raw
        rows$OD.corrected <- if (bg$empty) NA_real_ else corrected
        rows$.od_raw <- NULL
        rows$flag <- flag
        # The signal at or below the background is kept apart from the flag, when it occurs
        if (any(at_blank_well, na.rm = TRUE)) rows$OD.le.blank <- at_blank_well
        rownames(rows) <- NULL
        rows
    }

    # The quality controls below keep their values: the run is judged on them
    sample_data <- quantify(data[data$type == 'sample', , drop = FALSE], extrapolate, substitute,
                            calibration$accepted, if (lod_ok) lod_info$od)
    # Without exploration only the values of the sample result are kept, with their intervals
    if (!isTRUE(explore)) {
        sample_data$conc.est <- NULL
        sample_data$conc.lower[is.na(sample_data$conc)] <- NA_real_
        sample_data$conc.upper[is.na(sample_data$conc)] <- NA_real_
        sample_data$value.source[is.na(sample_data$conc)] <- value_sources()$none
    }
    # Wells without a value for the sample result (exploratory values do not count); with the exploration,
    # the values these wells got in C.est and those left without any
    missing <- is.na(sample_data$conc)
    if (any(missing)) {
        estimates <- ''
        if ('conc.est' %in% names(sample_data) && any(missing & !is.na(sample_data$conc.est))) {
            valued <- missing & !is.na(sample_data$conc.est)
            none <- missing & is.na(sample_data$conc.est)
            rest <- ''
            if (any(none)) {
                rest <- lin_message('note.not_quantified_rest', details = flag_counts(sample_data$flag[none]))
            }
            estimates <- lin_message('note.not_quantified_est', rest = rest,
                                     values = source_counts(sample_data$value.source[valued]))
        }
        notes <- c(notes, list(lin_message('note.not_quantified',
                                           n = sum(missing), total = nrow(sample_data),
                                           details = flag_counts(sample_data$flag[missing]),
                                           estimates = estimates)))
    }
    # The values left without an interval because it would be too wide to inform
    shown <- if ('conc.est' %in% names(sample_data)) sample_data$conc.est else sample_data$conc
    n_wide <- sum(sample_data$.wide & !is.na(shown))
    sample_data$.wide <- NULL
    if (n_wide > 0) {
        notes <- c(notes, list(lin_message('note.wide_interval', n = n_wide,
                                           fold = signif(standards_fold(fit$x), 3))))
    }

    qc <- NULL
    qc_rows <- data[data$type == 'QC', , drop = FALSE]
    if (nrow(qc_rows) > 0) {
        measured <- quantify(qc_rows)
        qc <- measured[, intersect(c('well', 'id'), names(measured)), drop = FALSE]
        qc$nominal <- qc_rows$conc
        qc$OD <- measured$OD
        qc$conc <- measured$conc
        qc$recovery <- 100 * measured$conc / qc_rows$conc
        qc$flag <- measured$flag
        qc$OD.le.blank <- measured$OD.le.blank
        qc <- drop_empty_columns(qc, c('well', 'id'))
    }

    manual <- std$excluded[std$excluded$reason == FLAGS$excluded, , drop = FALSE]
    exclusions <- data.frame(standard = standard_names(manual$conc, level_map), key = manual$.key,
                             conc = manual$conc, OD = manual$OD, reason = manual$comment)

    # With points excluded by the user, the fit on all standards is kept for comparison
    original_fit <- NULL
    effect <- NULL
    if (nrow(manual) > 0) {
        all_std <- split_standards(data[data$type == 'standard', , drop = FALSE], log_scale, at_blank = at_blank)$used
        original_fit <- tryCatch(fit_curve(all_std, model, linear, weights), error = function(e) NULL)
        if (!is.null(original_fit)) original_fit$interval <- fit$interval
        if (!is.null(original_fit)) {
            # The levels accepted after the exclusions are those of the standards table
            effect <- exclusion_effect(original_fit, fit, all_std, manual$.key, criteria, levels = level_map,
                                       wells = std_wells, assessed = standards)
        }
    }

    rownames(standard_data) <- NULL
    # The standards keep the OD as measured next to the corrected one
    standard_data$OD.raw <- standard_data$.od_raw
    standard_data$.od_raw <- NULL
    sample_data$type <- NULL
    sample_data$.key <- NULL
    sample_data <- drop_empty_columns(sample_data, c('well', 'id'))
    sample_data$included <- included_wells(sample_data, criteria)

    quality <- assess_run(fit, standards, calibration, sample_data, qc, conc_range, lof, criteria,
                          background = bg$status)
    notes <- c(notes, quality$reasons, quality$warnings)
    # The notes of a curve fitted on the OD as measured would mislead: only the reason is kept
    if (bg$empty) notes <- quality$reasons

    list(model_direct = fit,
         fit = fit,
         model = model,
         linear_scale = poly_degree(model) > 0 && !log_scale,
         interval = fit$interval,
         monotonic = monotonic,
         weights = weights,
         nc_value = bg$value,
         background = bg,
         standard_data = standard_data,
         calibration_pool = pool,
         excluded_standards = std$excluded,
         exclusions = exclusions,
         original_fit = original_fit,
         exclusion_effect = effect,
         calibration_range = conc_range,
         standard_range = fit$conc_range,
         quality = quality,
         back_calc = back_calculate(fit),
         lack_of_fit = lof,
         notes = notes,
         result = sample_data,
         qc = qc,
         explore = isTRUE(explore),
         extrapolate = intersect(c('below', 'above'), extrapolate),
         lod = lod_info,
         substitution = list(method = substitution, value = if (is.null(substitute)) NA_real_ else substitute),
         at_blank = at_blank,
         increasing = increasing,
         standard_keys = as.character(data$.key[data$type == 'standard']),
         standard_levels = level_map)
}


#' Drop Columns Without Values
#'
#' @param data A data.frame.
#' @param columns Columns to drop if they are absent or contain only `NA`.
#'
#' @return The data.frame.
#' @keywords internal
drop_empty_columns <- function(data, columns) {
    for (col in columns) {
        if (is.null(data[[col]]) || all(is.na(data[[col]]))) data[[col]] <- NULL
    }
    data
}

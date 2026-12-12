# Flags and reported values of sample wells: FLAGS, value sources, substitution below the LOD,
# limit of detection, classification of wells against the calibration range and their reported values.
# Key: FLAGS, value_sources(), substitution_methods(), detection_limit(), classify_wells(), well_values().
# Called by calculate() (calibration.R); flag texts: i18n keys flag.* / value.*.

#' Result Flags
#'
#' Status codes assigned to wells: the Range status (`RS`) of a sample well,
#' its position against the accepted range or the reason why it cannot be
#' determined. Only sample wells flagged `"OK"` have a value in `conc`;
#' `conc.est` holds every value of the well (see [well_values()]). The
#' codes are stored in English; use [translate_flags()] for display.
#'
#' - `ok` (`"OK"`): the OD lies within the calibration range.
#' - `below` (`"< LLOQ"`): below the lowest standard used in the fit.
#' - `above` (`"> ULOQ"`): above the highest standard used in the fit.
#' - `od_le_nc` (`"OD <= blank"`): background-subtracted OD is zero or negative.
#' - `no_solution` (`"No solution"`): the OD cannot be reached by the curve.
#' - `missing` (`"Missing OD"`): the OD value is empty.
#' - `excluded` (`"Excluded"`): a standard point excluded by the user.
#' - `no_background` (`"Background unavailable"`): background subtraction was
#'   chosen, but no well of the chosen roles is usable; no well gets a
#'   concentration until a background well is restored or "no background
#'   subtraction" is chosen (see [background_summary()]).
#' - `no_range` (`"Range not accepted"`): the calibration is rejected, so the
#'   sample well has no accepted range to be placed in.
#'
#' Flags of replicate groups (see [assess_run()]):
#'
#' - `high_cv` (`"High CV"`): the CV of replicates exceeds the limit.
#' - `nonlinear` (`"Dilution non-linear"`): the dilutions of the sample do not agree.
#'
#' The codes `"< LLOQ"` and `"> ULOQ"` are kept for compatibility: the
#' limits are the lowest and highest accepted calibrators of the plate (see
#' [qc_criteria()], argument `range`), not the limits set by a method; the
#' app shows them as below the lowest and above the highest calibrator.
#'
#' @export
FLAGS <- list(ok = 'OK',
              below = '< LLOQ',
              above = '> ULOQ',
              od_le_nc = 'OD <= blank',
              no_solution = 'No solution',
              missing = 'Missing OD',
              excluded = 'Excluded',
              high_cv = 'High CV',
              nonlinear = 'Dilution non-linear',
              no_background = 'Background unavailable',
              no_range = 'Range not accepted')


#' Value Sources of Sample Wells
#'
#' Where the value of a sample well comes from (`VS`), independently of its
#' Range status (see [FLAGS]) and of its use in the sample result.
#'
#' @return A named list of codes.
#' @keywords internal
value_sources <- function() {
    list(interpolated = 'Interpolated', extrapolated = 'Extrapolated', substituted = 'Substituted',
         none = 'No estimate')
}


#' Short Labels of the Value Sources
#'
#' Shown in the tables and exports, the same in every language, so that a
#' filter on an imported table does not depend on the language of the app.
#' `"None"` rather than `"NA"`, which R would read as a missing value.
#'
#' @return A named character vector: the label of each code of
#'   [value_sources()].
#' @keywords internal
value_source_labels <- function() {
    codes <- value_sources()
    stats::setNames(c('Interp', 'Extrap', 'Subst', 'None'),
                    c(codes$interpolated, codes$extrapolated, codes$substituted, codes$none))
}


#' Substitution of Values Below the Limit of Detection
#'
#' Exploratory values for the sample wells whose signal cannot be told from
#' the background (see [calculate()]):
#'
#' * `"none"`: no value;
#' * `"lod_sqrt2"`: LOD / sqrt(2), and `"lod_half"`: LOD / 2 (Hornung and
#'   Reed, 1990: LOD / sqrt(2) for data of moderate skewness, geometric SD
#'   below 3; LOD / 2 for highly skewed data); they need a limit of detection
#'   (see [detection_limit()]);
#' * `"fixed"`: a value chosen by the user (by default 0).
#'
#' Each is a concentration in the well, multiplied by the dilution factor
#' like the values from the curve. The fixed value is given to the wells with
#' OD at or below the blank, the values from the LOD to the wells below the
#' LOD (see [calculate()]).
#'
#' @return Character vector of codes.
#' @export
substitution_methods <- function() c('none', 'lod_sqrt2', 'lod_half', 'fixed')


#' Limit of Detection of a Run
#'
#' The limit of detection (LOD) as a concentration in the well, with the
#' signal (background-subtracted OD) at which the curve reaches it:
#'
#' * a value entered by the user (a LOD known for the method);
#' * `"blank"`: the experimental LOD of the run, f^-1(3 SD) of the background
#'   wells subtracted (their mean is the zero of the corrected signal). It
#'   needs at least three such wells; it is not a validated limit.
#'
#' The LOD is used only on a curve that increases with the concentration
#' (a weak signal means a low concentration) and only below the lowest
#' calibrator of the quantification range.
#'
#' @param fit A `lin_fit` object.
#' @param lod A positive concentration or `"blank"`.
#' @param bg Background correction (see [background_summary()]).
#' @param lloq Lower limit of the quantification range.
#' @param increasing Whether the curve increases (see [curve_increasing()]).
#'
#' @return A list with `source` (`"manual"` or `"blank"`), `value` (the LOD,
#'   `NA` when it cannot be determined), `od` (its signal), `n` (background
#'   wells of the experimental LOD), `sd` (their SD) and `status`: `"ok"`, or
#'   why the LOD is not used: `"decreasing"`, `"no_background"` (no
#'   background subtracted), `"few_blanks"` (fewer than three wells),
#'   `"no_solution"` (the curve does not reach 3 SD) or `"above_lloq"`.
#' @keywords internal
detection_limit <- function(fit, lod, bg, lloq, increasing) {
    blank <- identical(lod, 'blank')
    out <- list(source = if (blank) 'blank' else 'manual', value = NA_real_, od = NA_real_,
                n = if (blank) bg$n else NA_integer_, sd = if (blank) bg$sd else NA_real_, status = 'ok')
    if (blank) {
        if (!identical(bg$status, 'ok')) {
            out$status <- 'no_background'
        } else if (bg$n < 3 || !is.finite(bg$sd)) {
            out$status <- 'few_blanks'
        } else {
            out$od <- 3 * bg$sd
            value <- if (out$od > 0) inverse_fun(fit, out$od) else NA_real_
            if (is.na(value) || value <= 0) out$status <- 'no_solution' else out$value <- value
        }
    } else {
        out$value <- lod
        out$od <- curve_fun(fit, lod)
    }
    if (out$status != 'ok') return(out)
    if (!isTRUE(increasing)) {
        out$status <- 'decreasing'
    } else if (!is.finite(out$od)) {
        out$status <- 'no_solution'
    } else if (!is.na(lloq) && out$value >= lloq) {
        out$status <- 'above_lloq'
    }
    out
}


#' Classify Wells by Signal, Inverse and Calibration Range
#'
#' Three separate properties of each well, from which the flag follows:
#'
#' * `at.blank`: the background-subtracted OD is zero or negative (a fact
#'   about the signal; by itself it does not remove the concentration);
#' * `inverse`: why the curve gives no concentration (see
#'   [inverse_reason()]), `NA` when it gives one; with the rule `"exclude"`
#'   (or on log10 scales) a signal at or below the background has none
#'   (`"od_le_blank"`);
#' * `range`: `"below"`, `"within"` or `"above"` the calibration range, `NA`
#'   without a concentration.
#'
#' The flag: `"Missing OD"` without an OD; `"OD <= blank"` when the signal at
#' or below the background has no inverse; `"No solution"` for the other
#' failures of the inverse; otherwise `"< LLOQ"`, `"OK"` or `"> ULOQ"`. The
#' range is never overwritten by the signal.
#'
#' @param fit A `lin_fit` object.
#' @param od Background-subtracted ODs.
#' @param conc Concentrations from the inverse of the curve (before the
#'   dilution correction), see [inverse_predict_ci()].
#' @param conc_range Quantification range (LLOQ, ULOQ).
#' @param at_blank Rule for a signal at or below the background (see
#'   [blank_rules()]).
#'
#' @return A data.frame with `at.blank`, `inverse`, `range` and `flag`.
#' @keywords internal
classify_wells <- function(fit, od, conc, conc_range, at_blank = 'range') {
    at <- !is.na(od) & od <= 0
    inverse <- inverse_reason(fit, od)
    if (!blank_usable(fit$log_scale, at_blank)) inverse[at] <- 'od_le_blank'
    inverse[is.na(inverse) & is.na(conc)] <- 'no_solution'
    has <- is.na(inverse)
    tol <- 1e-9 * diff(range(conc_range))
    range <- rep(NA_character_, length(od))
    range[has] <- 'within'
    range[has & conc > conc_range[2] + tol] <- 'above'
    range[has & conc < conc_range[1] - tol] <- 'below'
    flag <- c(below = FLAGS$below, within = FLAGS$ok, above = FLAGS$above)[range]
    flag[!has] <- FLAGS$no_solution
    flag[!has & inverse == 'od_le_blank'] <- FLAGS$od_le_nc
    flag[is.na(od)] <- FLAGS$missing
    data.frame(at.blank = at, inverse = inverse, range = range, flag = unname(flag))
}


#' Intervals Too Wide to Inform
#'
#' A confidence interval whose limits differ (as a ratio) by more than the
#' lowest and the highest standards do does not place the concentration even
#' within the calibration: it occurs near the plateau or the turning point of
#' a curve, or with an OD of very low weight. Its limits, which may reach many
#' orders of magnitude, are not shown.
#'
#' @param lower,upper Limits of the intervals (see [inverse_predict_ci()]).
#' @param standards Concentrations of the standards of the fit.
#'
#' @return `wide_interval()`: a logical vector, `FALSE` without an interval.
#'   `standards_fold()`: the ratio of the highest to the lowest standard above
#'   zero.
#' @keywords internal
wide_interval <- function(lower, upper, standards) {
    # As logarithms: a lower limit may be zero and an upper one infinite in double precision
    width <- log(upper) - log(lower)
    (width > log(standards_fold(standards))) %in% TRUE
}

#' @rdname wide_interval
standards_fold <- function(standards) {
    positive <- standards[!is.na(standards) & standards > 0]
    if (length(positive) == 0) NA_real_ else max(positive) / min(positive)
}


#' Values of Sample Wells
#'
#' Keeps the value for the sample result apart from the full exploratory set:
#'
#' * `conc`: an interpolated value within the range of an accepted calibration,
#'   the only value used for the sample result;
#' * `conc.est`: every value of the well, for exploration: the value in `conc`,
#'   an extrapolated or a substituted value (when the options ask for them),
#'   or any value of a rejected calibration. Its origin is in `value.source`.
#'
#' With a limit of detection (`below_lod`), the extrapolation below the range
#' stops at it: the wells below the LOD get only the substituted value. Without
#' it the substitution applies to the wells whose signal is at or below the
#' background.
#'
#' The interval belongs to the value of the well; a substituted value is not
#' estimated from the curve and has none, nor does a value whose interval is
#' too wide to inform (see [wide_interval()]).
#'
#' @param conc,lower,upper Dilution-corrected concentrations and intervals
#'   from the inverse of the curve.
#' @param flag Flags from [classify_wells()].
#' @param at_blank Logical: the signal is at or below the background.
#' @param extrapolate See [calculate()].
#' @param substitute The substituted concentration in the well (see
#'   [substitution_methods()]), or `NULL` for none.
#' @param accepted Whether the calibration is accepted. Without it the wells
#'   placed against the range get the flag `"Range not accepted"`.
#' @param below_lod Logical: the signal lies below that of the LOD; `NULL`
#'   without a LOD.
#' @param dilution Dilution factors, for the substituted value.
#'
#' @return A data.frame with `conc`, `conc.est`, `conc.lower`, `conc.upper`,
#'   `flag` and `value.source` (see [value_sources()]).
#' @keywords internal
well_values <- function(conc, lower, upper, flag, at_blank, extrapolate = character(0), substitute = NULL,
                        accepted = TRUE, below_lod = NULL, dilution = 1) {
    codes <- value_sources()
    within <- flag == FLAGS$ok
    outside <- (flag == FLAGS$below & 'below' %in% extrapolate) | (flag == FLAGS$above & 'above' %in% extrapolate)
    # Below the LOD the signal is not told from the background: no value from the curve
    if (!is.null(below_lod)) outside <- outside & !below_lod
    # A concentration within the range is kept even if the signal is at the background
    censored <- (if (is.null(below_lod)) at_blank else below_lod) & !within
    substituted <- !is.null(substitute) & censored
    source <- rep(codes$none, length(flag))
    source[within] <- codes$interpolated
    source[outside] <- codes$extrapolated
    source[substituted] <- codes$substituted
    value <- ifelse(within | outside, conc, NA_real_)
    if (!is.null(substitute)) value[substituted] <- (substitute * rep_len(dilution, length(flag)))[substituted]
    from_curve <- (within | outside) & !substituted
    reported <- within & isTRUE(accepted)
    if (!isTRUE(accepted)) flag[flag %in% c(FLAGS$ok, FLAGS$below, FLAGS$above)] <- FLAGS$no_range
    data.frame(conc = ifelse(reported, value, NA_real_),
               conc.est = value,
               conc.lower = ifelse(from_curve, lower, NA_real_),
               conc.upper = ifelse(from_curve, upper, NA_real_),
               flag = unname(flag),
               value.source = source)
}

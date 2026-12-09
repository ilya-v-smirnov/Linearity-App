# Acceptance criteria: inclusive limits with a tolerance, qc_criteria(), rules for lost replicates, boundary
# calibrators and single replicates, presets (ICH M10, colorimetric) and analysis types.
# Key: within_limit(), exceeds_limit(), qc_criteria(), criteria_presets(), preset_criteria(), analysis_types().
# Editor UI: mod_quality.R (mod_criteria_*); the criteria list is used by all quality_*.R files.

#' Is a Value Within Its Limit?
#'
#' The limits of the acceptance criteria are inclusive: a bias of exactly
#' +20 % passes a limit of 20 %. Computed in binary floating point, such a
#' value can exceed the limit by its last digit (100 * (0.84 - 0.70) / 0.70 is
#' 20.000000000000004), so the comparison allows a tolerance of 1e-9 of the
#' limit, far above rounding errors and far below any meaningful difference.
#' Every status, highlight and plot compares with the limits through these
#' functions, so that they agree.
#'
#' @param x Values (a bias or a deviation is taken in absolute value).
#' @param limit Limits (recycled).
#'
#' @return `within_limit()`: `TRUE` where `|x|` is within the limit, `FALSE`
#'   where it exceeds it or is `NA`. `exceeds_limit()`: `TRUE` where `|x|`
#'   exceeds the limit, `FALSE` where it is within it or is `NA`.
#'   `limit_tolerance()`: the tolerance of each limit.
#' @keywords internal
within_limit <- function(x, limit) !is.na(x) & abs(x) <= limit + limit_tolerance(limit)

#' @rdname within_limit
#' @keywords internal
exceeds_limit <- function(x, limit) !is.na(x) & abs(x) > limit + limit_tolerance(limit)

#' @rdname within_limit
#' @keywords internal
limit_tolerance <- function(limit) 1e-9 * pmax(1, abs(limit))


#' Acceptance Criteria
#'
#' Default values follow ICH M10 (2022) for ligand binding assays: standards
#' and QC within +-20 % of the nominal concentration (+-25 % at the lowest and
#' highest level), precision (CV) <= 20 % (25 % at the ends of the range), at
#' least 75 % and at least 6 standard levels accepted, at least 2/3 of all QC
#' and 50 % of each QC level within limits, dilution linearity within +-20 %
#' with CV <= 20 %.
#'
#' @param std_bias,std_bias_edge Allowed bias of back-calculated standards (%),
#'   inside the range and at the boundary calibrators (lowest and highest level).
#' @param cv,cv_edge Allowed CV of the back-calculated concentrations of a
#'   standard level (%), inside the range and at the boundary calibrators.
#' @param sample_cv,sample_cv_edge Allowed CV of the concentrations of sample
#'   replicates (%), inside the range and near its ends; by default the same as
#'   `cv` and `cv_edge`.
#' @param min_fraction,min_levels Minimum fraction and number of accepted standard levels.
#' @param qc_bias,qc_bias_edge Allowed bias of QC (%), inside the range and near its ends.
#' @param qc_fraction,qc_level_fraction Minimum fraction of all QC wells and of
#'   the wells of each QC level within limits.
#' @param dilution_bias,dilution_cv Allowed deviation (%) of a dilution from
#'   the mean of all dilutions of a sample, and CV (%) across dilutions.
#' @param range Quantification range: `"accepted"` (from the lowest to the
#'   highest accepted standard level) or `"all"` (all standards used in the fit).
#' @param edge Concentrations within this factor of the boundary calibrators
#'   (the lowest and highest accepted calibrator of the plate) use the
#'   `_edge` limits.
#' @param singlets Are standard levels planned as single wells accepted (by
#'   their bias, the CV cannot be assessed)? Only the plan counts: a level
#'   planned in replicate that keeps one result follows `replicate_loss`.
#' @param edge_levels Which standard levels are the boundary calibrators that
#'   use the `_edge` limits of the standards: `"plan"` (the lowest and highest
#'   level of the plate plan, whatever wells are lost or excluded: a level
#'   keeps its limits when the fit gets narrower) or `"fit"` (the lowest and
#'   highest level with wells in the fit, after the exclusions: a rule the
#'   method has to state). The presets use `"plan"`.
#' @param replicate_loss A standard level planned in replicate with a single
#'   back-calculated result: `"documented"` accepts it (by its bias, the CV
#'   cannot be assessed) only if every well lost before the fit was excluded
#'   by the user, who gives a reason; `"reject"` requires at least two
#'   back-calculated results whatever the reason of the loss. A well without
#'   an OD or left out automatically (OD <= blank) is not a documented loss
#'   (see [assess_standards()]).
#' @param single_replicate A sample replicate set planned in two or more wells
#'   with a single well within the accepted range: `"report"` gives its value
#'   as the result (the precision is not assessable), `"withhold"` gives no
#'   result. A well planned as single is not affected (see [included_wells()]).
#'
#' @return A list of class `lin_criteria`.
#' @export
#' @examples
#' qc_criteria()
#' qc_criteria(std_bias = 15, std_bias_edge = 20, cv = 15, cv_edge = 20)  # chromatography
qc_criteria <- function(std_bias = 20, std_bias_edge = 25, cv = 20, cv_edge = 25,
                        min_fraction = 0.75, min_levels = 6, sample_cv = cv, sample_cv_edge = cv_edge,
                        qc_bias = 20, qc_bias_edge = 25, qc_fraction = 2 / 3, qc_level_fraction = 0.5,
                        dilution_bias = 20, dilution_cv = 20, range = 'accepted', edge = 1.25,
                        singlets = TRUE, replicate_loss = 'documented', edge_levels = 'plan',
                        single_replicate = 'report') {
    out <- list(std_bias = std_bias, std_bias_edge = std_bias_edge, cv = cv, cv_edge = cv_edge,
                min_fraction = min_fraction, min_levels = min_levels,
                sample_cv = sample_cv, sample_cv_edge = sample_cv_edge,
                qc_bias = qc_bias, qc_bias_edge = qc_bias_edge, qc_fraction = qc_fraction,
                qc_level_fraction = qc_level_fraction, dilution_bias = dilution_bias,
                dilution_cv = dilution_cv, range = range, edge = edge, singlets = singlets,
                replicate_loss = replicate_loss, edge_levels = edge_levels,
                single_replicate = single_replicate)
    if (!(is.logical(singlets) && length(singlets) == 1 && !is.na(singlets))) {
        lin_abort('error.criteria', names = 'singlets')
    }
    if (!(length(replicate_loss) == 1 && replicate_loss %in% replicate_loss_rules())) {
        lin_abort('error.criteria', names = 'replicate_loss')
    }
    if (!(length(edge_levels) == 1 && edge_levels %in% edge_level_rules())) {
        lin_abort('error.criteria', names = 'edge_levels')
    }
    if (!(length(single_replicate) == 1 && single_replicate %in% single_replicate_rules())) {
        lin_abort('error.criteria', names = 'single_replicate')
    }
    numeric <- setdiff(names(out), c('range', 'singlets', 'replicate_loss', 'edge_levels', 'single_replicate'))
    bad <- numeric[!vapply(out[numeric], function(v) is.numeric(v) && length(v) == 1 && !is.na(v) && v >= 0,
                           logical(1))]
    if (length(bad) > 0) lin_abort('error.criteria', names = bad)
    if (!range %in% c('accepted', 'all')) lin_abort('error.criteria', names = 'range')
    structure(out, class = 'lin_criteria')
}


#' Rules for a Standard Level That Lost a Replicate
#'
#' See `replicate_loss` of [qc_criteria()].
#'
#' @return Character vector of rule codes.
#' @export
replicate_loss_rules <- function() c('documented', 'reject')


#' Rules for the Boundary Calibrators
#'
#' See `edge_levels` of [qc_criteria()].
#'
#' @return Character vector of rule codes.
#' @export
edge_level_rules <- function() c('plan', 'fit')


#' Rules for a Sample With One Usable Replicate
#'
#' See `single_replicate` of [qc_criteria()].
#'
#' @return Character vector of rule codes.
#' @keywords internal
single_replicate_rules <- function() c('report', 'withhold')


#' Presets of the Acceptance Criteria
#'
#' * `ich_m10`: ICH M10 (2022) for ligand binding assays (LBA), the defaults
#'   of [qc_criteria()];
#' * `colorimetric`: tighter limits for colorimetric assays (BCA, Griess).
#'
#' The custom criteria of a method start from those of `ich_m10`.
#'
#' @param part `"standards"` (the criteria of the standard curve step) or
#'   `"samples"` (the replicates, quality controls and dilutions of the result
#'   summary step).
#'
#' @return A named list (by preset code) of lists: `std_bias`,
#'   `std_bias_edge`, `cv`, `cv_edge`, `min_fraction` and `min_levels` for
#'   the standards; `sample_cv`, `sample_cv_edge`, `qc_bias`, `qc_bias_edge`,
#'   `qc_fraction`, `qc_level_fraction`, `dilution_bias` and `dilution_cv` for
#'   the samples.
#' @export
criteria_presets <- function(part = c('standards', 'samples')) {
    part <- match.arg(part)
    if (part == 'samples') {
        ich_m10 <- list(sample_cv = 20, sample_cv_edge = 25, qc_bias = 20, qc_bias_edge = 25,
                        qc_fraction = 2 / 3, qc_level_fraction = 0.5, dilution_bias = 20, dilution_cv = 20)
        colorimetric <- list(sample_cv = 15, sample_cv_edge = 20, qc_bias = 15, qc_bias_edge = 20,
                             qc_fraction = 2 / 3, qc_level_fraction = 0.5, dilution_bias = 15, dilution_cv = 15)
    } else {
        ich_m10 <- list(std_bias = 20, std_bias_edge = 25, cv = 20, cv_edge = 25, min_fraction = 0.75,
                        min_levels = 6)
        colorimetric <- list(std_bias = 15, std_bias_edge = 20, cv = 15, cv_edge = 20, min_fraction = 0.80,
                             min_levels = 5)
    }
    list(ich_m10 = ich_m10, colorimetric = colorimetric)
}


#' Types of Analysis
#'
#' The type of analysis chosen before the data are loaded sets the acceptance
#' criteria: `none` (not chosen yet: no data can be loaded), the presets of
#' [criteria_presets()] (`ich_m10` for LBA, `colorimetric`) and `custom` (the
#' values of the method, edited by the user).
#'
#' @return Character vector of type codes.
#' @keywords internal
analysis_types <- function() c('none', 'ich_m10', 'colorimetric', 'custom')


#' Acceptance Criteria of a Preset
#'
#' The limits of the standards and of the samples of a preset (see
#' [criteria_presets()]), with the rules of [qc_criteria()] at their
#' defaults.
#'
#' @param preset Preset code.
#'
#' @return A `lin_criteria` object.
#' @keywords internal
preset_criteria <- function(preset = c('ich_m10', 'colorimetric')) {
    preset <- match.arg(preset)
    do.call(qc_criteria, c(criteria_presets('standards')[[preset]], criteria_presets('samples')[[preset]]))
}

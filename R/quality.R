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


#' Coefficient of Variation in Percent
#' @keywords internal
cv_percent <- function(x) {
    x <- x[!is.na(x)]
    if (length(x) < 2 || mean(x) == 0) return(NA_real_)
    100 * stats::sd(x) / abs(mean(x))
}


#' Is a Concentration Near the Ends of the Range?
#' @keywords internal
near_edge <- function(conc, range, edge) {
    !is.na(conc) & (conc <= range[1] * edge | conc >= range[2] / edge)
}


#' Assess Standard Levels
#'
#' Back-calculates the standards used in the fit and checks, for each level,
#' the bias of the mean back-calculated concentration and the CV of the
#' back-calculated concentrations of the replicates. The boundary calibrators
#' use the `_edge` limits: by default the lowest and highest level of the
#' plate plan, which keep their limits, as the inner levels keep theirs, when
#' wells are excluded or lost; with `edge_levels = "fit"` (see
#' [qc_criteria()]) the lowest and highest level with wells in the fit.
#'
#' Each level counts its wells: planned (in the layout), measured (with an
#' OD), fitted (used in the fit) and back-calculated (with a concentration
#' from the inverse of the curve). The bias and the CV use the back-calculated
#' concentrations only; the CV of the OD is kept apart (`od.cv`). The status
#' of a level (`status`):
#'
#' * `pass`, `fail`: the bias and the CV against their limits;
#' * `incomplete`: some fitted wells have no back-calculated concentration
#'   (e.g. the OD lies outside the asymptotes); not accepted;
#' * `pass_no_cv`: planned in replicate, one result is left and every well
#'   lost before the fit was excluded by the user (with a reason), as the rule
#'   `replicate_loss = "documented"` allows; accepted by its bias, the CV is
#'   unavailable;
#' * `replicate_lost`: planned in replicate, one result is left, and the rule
#'   requires two results (`replicate_loss = "reject"`) or a well was lost
#'   without a documented reason (no OD, OD <= blank, ...); not accepted;
#' * `pass_singlet`, `singlet`: planned as a single well; accepted by its bias
#'   if the criteria allow singlets (`singlets`), otherwise not accepted;
#' * `no_points`: no well of the level in the fit; not accepted;
#' * `outside_interval`: the level lies outside the monotonic interval set
#'   for a quadratic curve (`fit$interval`); not accepted.
#'
#' @param fit A `lin_fit` object.
#' @param criteria See [qc_criteria()].
#' @param levels Concentrations of all standard wells of the run (one value
#'   per well, so that the planned replicates are counted); by default the
#'   wells of the fit. Not used with `wells`.
#' @param wells All standard wells of the run with `conc` and `OD` (`NA`
#'   where the OD is missing); optionally `key` (well ID), `lost` (why a
#'   well is not in the fit: `"excluded"` by the user, `"missing"` OD or
#'   `"od_le_blank"`; `NA` for the wells of the fit) and `comment` (the reason
#'   given by the user). Without `lost`, a well without an OD is `"missing"`
#'   and the other wells left out of the fit have no known reason.
#'
#' @return A data.frame with one row per level: `conc`, `role` (in the plate
#'   plan: `"lowest"`, `"highest"` or `"inner"` level), `position` (in the
#'   range of the fit: the same codes, `"none"` without wells in the fit), `n`
#'   (wells in the fit), `n.planned`, `n.measured`, `n.calc` (back-calculated), `od.mean`,
#'   `od.cv`, `calc.mean`, `calc.cv` (%), `bias` (%), `bias.limit`,
#'   `cv.limit`, `status`, `pass`, `failed` (wells of the fit without a
#'   back-calculated concentration: a data.frame with `key` and `reason` for
#'   each level, see [inverse_reason()]) and `lost` (all wells of the level
#'   without a back-calculated concentration, lost before the fit or by the
#'   inverse: a data.frame with `key`, `reason` and `comment` for each level).
#' @export
assess_standards <- function(fit, criteria = qc_criteria(), levels = NULL, wells = NULL) {
    bc <- back_calculate(fit)
    ends <- range(bc$conc)
    rule <- if (is.null(criteria$replicate_loss)) 'documented' else criteria$replicate_loss
    if (!is.null(wells)) {
        wells <- wells[!is.na(wells$conc), , drop = FALSE]
        if (is.null(wells$lost)) wells$lost <- ifelse(is.na(wells$OD), 'missing', NA_character_)
        if (is.null(wells$key)) wells$key <- rep(NA_character_, nrow(wells))
        if (is.null(wells$comment)) wells$comment <- rep(NA_character_, nrow(wells))
    }
    planned <- if (!is.null(wells)) wells$conc else levels
    planned <- planned[!is.na(planned)]
    measured <- if (!is.null(wells)) wells$conc[!is.na(wells$OD)] else planned
    all_levels <- sort(unique(c(bc$conc, planned)))
    # The role of a level in the plate plan and its position in the range of the fit are kept apart;
    # the rule of the criteria says which of them makes a boundary calibrator
    plan_ends <- range(all_levels)
    edge_rule <- if (is.null(criteria$edge_levels)) 'plan' else criteria$edge_levels
    end_of <- function(lv, ends) if (lv <= ends[1]) 'lowest' else if (lv >= ends[2]) 'highest' else 'inner'
    rows <- lapply(all_levels, function(lv) {
        b <- bc[bc$conc == lv, ]
        n_fit <- nrow(b)
        n_planned <- max(sum(planned == lv), n_fit)
        n_measured <- max(sum(measured == lv), n_fit)
        # Wells lost before the fit, with their reasons; the loss is documented when every lost well
        # was excluded by the user (a reason is required)
        before <- if (is.null(wells)) {
            data.frame(key = character(0), reason = character(0), comment = character(0))
        } else {
            w <- wells[wells$conc == lv & !is.na(wells$lost), , drop = FALSE]
            data.frame(key = as.character(w$key), reason = w$lost, comment = as.character(w$comment))
        }
        n_lost <- n_planned - n_fit
        documented <- n_lost > 0 && nrow(before) == n_lost && all(before$reason == 'excluded')
        calc <- b$calc[!is.na(b$calc)]
        n_calc <- length(calc)
        role <- end_of(lv, plan_ends)
        position <- if (n_fit == 0) 'none' else end_of(lv, ends)
        edge <- if (edge_rule == 'plan') role != 'inner' else lv <= ends[1] || lv >= ends[2]
        bias_limit <- if (edge) criteria$std_bias_edge else criteria$std_bias
        cv_limit <- if (edge) criteria$cv_edge else criteria$cv
        calc_mean <- if (n_calc > 0) mean(calc) else NA_real_
        bias <- 100 * (calc_mean - lv) / lv
        calc_cv <- cv_percent(calc)
        within <- within_limit(bias, bias_limit) && (is.na(calc_cv) || within_limit(calc_cv, cv_limit))
        outside <- !is.null(fit$interval) &&
            (lv < fit$interval[1] * (1 - 1e-9) || lv > fit$interval[2] * (1 + 1e-9))
        status <- if (n_fit == 0) {
            'no_points'
        } else if (outside) {
            'outside_interval'
        } else if (n_calc < n_fit) {
            'incomplete'
        } else if (n_calc == 1 && n_planned >= 2 && !(rule == 'documented' && documented)) {
            # A replicate left alone: by the plan, not as a singlet
            'replicate_lost'
        } else if (!within) {
            'fail'
        } else if (n_calc >= 2) {
            'pass'
        } else if (n_planned >= 2) {
            'pass_no_cv'
        } else if (isFALSE(criteria$singlets)) {
            'singlet'
        } else {
            'pass_singlet'
        }
        out <- data.frame(conc = lv, role = role, position = position,
                          n = n_fit, n.planned = n_planned, n.measured = n_measured, n.calc = n_calc,
                          od.mean = if (n_fit > 0) mean(b$OD) else NA_real_,
                          od.cv = if (n_fit > 0) cv_percent(b$OD) else NA_real_,
                          calc.mean = calc_mean, calc.cv = calc_cv, bias = bias, bias.limit = bias_limit,
                          cv.limit = cv_limit, status = status,
                          pass = status %in% c('pass', 'pass_no_cv', 'pass_singlet'))
        lost <- is.na(b$calc)
        failed <- data.frame(key = b$key[lost], reason = b$reason[lost])
        list(row = out, failed = failed,
             lost = rbind(before, data.frame(key = as.character(failed$key), reason = failed$reason,
                                             comment = rep(NA_character_, nrow(failed)))))
    })
    out <- do.call(rbind, lapply(rows, `[[`, 'row'))
    out$failed <- lapply(rows, `[[`, 'failed')
    out$lost <- lapply(rows, `[[`, 'lost')
    out
}


#' Acceptance of the Calibration
#'
#' The calibration is accepted if at least `min_fraction` of all standard
#' levels of the run, and at least `min_levels` levels, are accepted. The CV
#' of a level with a single result (a singlet, or a replicate left alone)
#' cannot be assessed: when fewer than
#' `min_levels` accepted levels have an assessed CV, the calibration is
#' accepted with this exception (`status = "accepted_no_cv"`).
#'
#' @param standards Output of [assess_standards()] with all levels of the run.
#' @param criteria See [qc_criteria()].
#'
#' @return A list with `n_levels`, `n_pass`, `n_needed`, `accepted`,
#'   `n_no_cv` (accepted levels whose CV cannot be assessed), `n_cv`
#'   (accepted levels with an assessed CV), `n_cv_needed` (`min_levels`),
#'   `status`
#'   (`"accepted"`, `"accepted_no_cv"` or `"rejected"`), `lloq` and `uloq`
#'   (lowest and highest accepted level, `NA` if none).
#' @keywords internal
calibration_acceptance <- function(standards, criteria = qc_criteria()) {
    n_levels <- nrow(standards)
    n_pass <- sum(standards$pass)
    # 0.7 * 10 is 7.000000000000001 in floating point: without the tolerance 8 levels would be needed
    needed <- max(ceiling(criteria$min_fraction * n_levels - 1e-9), criteria$min_levels)
    passed <- standards$conc[standards$pass]
    accepted <- n_pass >= needed
    n_no_cv <- sum(standards$pass & is.na(standards$calc.cv))
    n_cv <- n_pass - n_no_cv
    status <- if (!accepted) 'rejected' else if (n_cv < criteria$min_levels) 'accepted_no_cv' else 'accepted'
    list(n_levels = n_levels, n_pass = n_pass, n_needed = needed,
         accepted = accepted, n_no_cv = n_no_cv, n_cv = n_cv, n_cv_needed = criteria$min_levels,
         status = status,
         lloq = if (length(passed) > 0) min(passed) else NA_real_,
         uloq = if (length(passed) > 0) max(passed) else NA_real_)
}


#' Columns of a Well That Are Not Attributes of the Sample
#'
#' The well itself, its role, code, dilution and replicate number, and the
#' values measured or calculated for it.
#'
#' @return Character vector.
#' @keywords internal
well_value_columns <- function() {
    c('well', 'type', 'id', 'dilution', 'rep', 'OD', 'OD.corrected', 'OD.le.blank', 'conc', 'conc.est',
      'conc.lower', 'conc.upper', 'flag', 'value.source', 'included')
}


#' Columns Identifying a Sample and Its Replicate Sets
#'
#' A sample is identified by its name, date and every additional column of the
#' data (e.g. a plate or a preparation). A technical replicate set is a sample
#' at one dilution with one well code (`id`, plate format): its wells are the
#' replicates, whatever grouping the result summary shows.
#'
#' @param result Well-level sample results.
#'
#' @return `sample_key_columns()`, `technical_columns()`: character vectors.
#'   `sample_keys()`, `technical_sets()`: labels, one per well (`NULL` from
#'   `sample_keys()` without columns identifying a sample).
#' @name replicate_keys
#' @keywords internal
NULL

#' @rdname replicate_keys
sample_key_columns <- function(result) setdiff(names(result), well_value_columns())

#' @rdname replicate_keys
technical_columns <- function(result) {
    code <- if ('id' %in% names(result) && !anyNA(result$id)) 'id'
    c(code, sample_key_columns(result), intersect('dilution', names(result)))
}

#' @rdname replicate_keys
sample_keys <- function(result) {
    cols <- sample_key_columns(result)
    if (length(cols) == 0) NULL else row_keys(result, cols)
}

#' @rdname replicate_keys
technical_sets <- function(result) row_keys(result, technical_columns(result))


#' Keys of Rows
#'
#' @param x A data.frame.
#' @param cols Columns of the key.
#'
#' @return Character vector, one label per row.
#' @keywords internal
row_keys <- function(x, cols) {
    if (length(cols) == 0) return(rep('', nrow(x)))
    do.call(paste, c(lapply(x[cols], as.character), sep = ' | '))
}


#' Rows of the Result Summary
#'
#' Wells with the same values of `group_vars` form a row. Without grouping
#' columns, a row is a technical replicate set (see [technical_sets()]).
#'
#' @param result Well-level results.
#' @param group_vars Grouping columns, or `NULL` for the technical sets.
#'
#' @return Character vector of group labels.
#' @keywords internal
replicate_groups <- function(result, group_vars = NULL) {
    if (length(group_vars) == 0) group_vars <- technical_columns(result)
    row_keys(result, group_vars)
}


#' Replicate Sets Split by Additional Columns
#'
#' Wells of a sample at one dilution (same name and date) whose code or
#' additional columns differ belong to separate replicate sets: they are not
#' replicates of each other. Usually a preparation or a plate; a column that
#' changes from well to well (e.g. a comment) splits the replicates too.
#'
#' @inheritParams replicate_keys
#'
#' @return A list with `n` (samples at a dilution split into several sets) and
#'   `columns` (the columns that split them), or `NULL` for none.
#' @keywords internal
technical_split <- function(result) {
    core <- intersect(c('sample.name', 'sample.date', 'dilution'), names(result))
    extra <- setdiff(technical_columns(result), core)
    if (length(core) == 0 || length(extra) == 0 || nrow(result) == 0) return(NULL)
    core_key <- row_keys(result, core)
    varies <- extra[vapply(extra, function(col) {
        any(tapply(as.character(result[[col]]), core_key, function(x) length(unique(x)) > 1))
    }, logical(1))]
    if (length(varies) == 0) return(NULL)
    split_sets <- tapply(technical_sets(result), core_key, function(x) length(unique(x)) > 1)
    list(n = sum(split_sets), columns = varies)
}


#' Additional Columns That Can Be Hidden
#'
#' The additional columns of the data (not expected by the format, see
#' [sample_key_columns()]) are part of the identity of a sample. One with a
#' single value for each sample (name and date), e.g. a note on the sample,
#' can be left out of the tables of the result summary: the rows stay
#' distinct. One whose values differ within a sample (e.g. a plate) tells its
#' rows apart and is always shown. Columns without a value are not shown
#' anyway and are left out of both.
#'
#' @param samples Replicate sets of [assess_samples()] (`samples`).
#'
#' @return A list with `hideable` and `fixed`, character vectors of column
#'   names in the order of the data; `NULL` without additional columns.
#' @keywords internal
hideable_columns <- function(samples) {
    if (is.null(samples) || nrow(samples) == 0) return(NULL)
    core <- intersect(c('sample.name', 'sample.date'), names(samples))
    extra <- setdiff(names(samples), c(sample_value_columns(), well_value_columns(), core))
    extra <- extra[vapply(extra, function(col) {
        x <- samples[[col]]
        any(!is.na(x) & nzchar(as.character(x)))
    }, logical(1))]
    if (length(extra) == 0) return(NULL)
    key <- row_keys(samples, core)
    single <- vapply(extra, function(col) {
        length(core) > 0 && all(tapply(as.character(samples[[col]]), key, function(x) length(unique(x)) == 1))
    }, logical(1))
    list(hideable = extra[single], fixed = extra[!single])
}


#' Wells Planned and Usable in Each Replicate Set
#'
#' @inheritParams replicate_keys
#'
#' @return A data.frame, one row per well: `set` (see [technical_sets()]),
#'   `usable` (a value within the accepted range), `n.set` (wells planned in
#'   the set) and `n.usable` (usable wells of the set).
#' @keywords internal
replicate_counts <- function(result) {
    set <- technical_sets(result)
    usable <- !is.na(result$conc)
    data.frame(set = set, usable = usable,
               n.set = stats::ave(rep(1, length(set)), set, FUN = length),
               n.usable = stats::ave(as.numeric(usable), set, FUN = sum))
}


#' Analyses Allowed by the Design of the Experiment
#'
#' Read from the layout of the plate, not from the values obtained: a design
#' with replicates whose wells all fall outside the range still has
#' replicates, whose sets say why they have no value. The result summary
#' shows only the analyses the design allows.
#'
#' @param result Well-level sample results.
#' @param qc Well-level QC results, or `NULL`.
#'
#' @return A list of three logicals: `replicates` (a technical replicate set,
#'   see [technical_sets()], planned in two or more wells), `dilutions` (a
#'   sample measured at two or more dilutions) and `qc` (QC wells on the
#'   plate).
#' @keywords internal
sample_design <- function(result, qc = NULL) {
    out <- list(replicates = FALSE, dilutions = FALSE, qc = !is.null(qc) && nrow(qc) > 0)
    if (is.null(result) || nrow(result) == 0) return(out)
    out$replicates <- any(table(technical_sets(result)) >= 2)
    key_cols <- sample_key_columns(result)
    if ('dilution' %in% names(result) && length(key_cols) > 0) {
        n <- tapply(result$dilution, row_keys(result, key_cols), function(x) length(unique(x[!is.na(x)])))
        out$dilutions <- any(n >= 2)
    }
    out
}


#' Wells Used in the Sample Result
#'
#' A well is used when it has a value within the accepted range (`conc`). With
#' the rule `"withhold"` (see [qc_criteria()]), a technical replicate set (see
#' [technical_sets()]) planned in two or more wells that keeps a single usable
#' well gives no result. Only the plan counts: a well planned as single is
#' used. The grouping of the result summary does not change it.
#'
#' @param result Well-level sample results.
#' @param criteria See [qc_criteria()].
#'
#' @return Logical vector, one element per well, in the order of `result`.
#' @keywords internal
included_wells <- function(result, criteria = qc_criteria()) {
    if (nrow(result) == 0) return(logical(0))
    counts <- replicate_counts(result)
    used <- counts$usable
    if (identical(criteria$single_replicate, 'withhold')) used[counts$n.set >= 2 & counts$n.usable == 1] <- FALSE
    used
}


#' Precision of a Row of the Summary
#'
#' The CV is computed within each technical replicate set of the row. The row
#' shows its worst set: `"high_cv"` if a set exceeds its limit, otherwise
#' `"not_assessable"` if a set has fewer than two used wells, otherwise
#' `"ok"`. Sets without used wells do not contribute to the result of the row
#' and are not considered.
#'
#' @param conc,dilution Concentrations and dilutions of the wells used.
#' @param set Replicate sets of these wells (see [technical_sets()]).
#' @param range Quantification range, or `NULL`.
#' @param criteria See [qc_criteria()].
#'
#' @return A list with `cv` (of the set farthest above or closest to its
#'   limit; `NA` when none can be computed), `limit` and `status`.
#' @keywords internal
group_precision <- function(conc, dilution, set, range = NULL, criteria = qc_criteria()) {
    if (length(conc) == 0) return(list(cv = NA_real_, limit = criteria$sample_cv, status = 'not_assessable'))
    parts <- split(seq_along(conc), factor(set, levels = unique(set)))
    cv <- vapply(parts, function(k) cv_percent(conc[k]), 0)
    # The limit near the ends of the range follows the concentration in the well
    limit <- vapply(parts, function(k) {
        edge <- !is.null(range) && near_edge(mean(conc[k] / dilution[k]), range, criteria$edge)
        if (edge) criteria$sample_cv_edge else criteria$sample_cv
    }, 0)
    assessed <- which(!is.na(cv))
    if (length(assessed) == 0) return(list(cv = NA_real_, limit = limit[[1]], status = 'not_assessable'))
    worst <- assessed[which.max(cv[assessed] - limit[assessed])]
    status <- if (any(exceeds_limit(cv, limit))) 'high_cv' else if (anyNA(cv)) 'not_assessable' else 'ok'
    list(cv = cv[[worst]], limit = limit[[worst]], status = status)
}


#' Summary of Sample Replicates
#'
#' The rows are the groups of `group_vars`, which only arrange the summary:
#' the replicates are always the technical sets (see [technical_sets()]) and
#' the dilutions are compared within a sample (see [assess_samples()]). The
#' statistics use only the wells of the sample result (see
#' [included_wells()]); exploratory values do not enter them.
#'
#' @param result Well-level sample results from [calculate()].
#' @param range Quantification range; `NULL` uses the limit inside the range
#'   (`sample_cv`) for every group.
#' @param criteria See [qc_criteria()].
#' @param group_vars Columns defining a row (see [replicate_groups()]); `NULL`
#'   for one row per technical replicate set.
#' @param linearity Agreement between the dilutions of the sample of each well
#'   (see [well_linearity()]), in the order of `result`; `NULL` for none.
#'
#' @return A data.frame with one row per group (in the order of the wells;
#'   with `group_vars`, ordered by the columns, each in the order of its first
#'   appearance): identification columns (`group_vars`, or those of
#'   [technical_columns()]), the descriptive statistics `n.samples` (samples
#'   with wells in the row, see [sample_keys()]), `n`, `n.quantified` (wells
#'   with a value within the accepted range), `n.included` (wells used in the
#'   result), `mean`, `sd`, `min`, `max` of the wells used; the replicate
#'   precision `cv` (%), `cv.limit`, `cv.status` (see [group_precision()]);
#'   the agreement between dilutions `cv.dilution` (% between the dilutions,
#'   the highest of the samples of the row), `cv.dilution.limit` and
#'   `linearity.status` (`"nonlinear"`, `"not_assessable"`, `"linear"`, the
#'   worst of the samples of the row, or `NA` for samples at one dilution); and
#'   `flag` (codes from [FLAGS] separated by `"; "`). `NULL` without wells.
#' @keywords internal
summarise_samples <- function(result, range = NULL, criteria = qc_criteria(), group_vars = NULL,
                              linearity = NULL) {
    if (is.null(result) || nrow(result) == 0) return(NULL)
    if (is.null(linearity)) linearity <- data.frame(status = rep(NA_character_, nrow(result)), cv = NA_real_)
    if (length(group_vars) > 0) {
        # Groups ordered column by column, each column in the order of its first appearance
        ranks <- lapply(group_vars, function(v) {
            x <- as.character(result[[v]])
            match(x, unique(x))
        })
        sorted <- do.call(order, ranks)
        result <- result[sorted, , drop = FALSE]
        linearity <- linearity[sorted, , drop = FALSE]
    }
    group <- replicate_groups(result, group_vars)
    id_cols <- if (length(group_vars) > 0) group_vars else technical_columns(result)
    dilution <- if ('dilution' %in% names(result)) result$dilution else rep(1, nrow(result))
    flag <- if ('flag' %in% names(result)) result$flag else rep(FLAGS$ok, nrow(result))
    included <- included_wells(result, criteria)
    sets <- technical_sets(result)
    samples <- sample_keys(result)
    rows <- lapply(split(seq_len(nrow(result)), factor(group, levels = unique(group))), function(i) {
        used <- i[included[i]]
        conc <- result$conc[used]
        precision <- group_precision(conc, dilution[used], sets[used], range, criteria)
        status <- linearity$status[i]
        lin_status <- c('nonlinear', 'not_assessable', 'linear')
        lin_status <- lin_status[lin_status %in% status][1]
        lin_cv <- linearity$cv[i]
        flags <- unique(flag[i][!is.na(flag[i]) & flag[i] != FLAGS$ok])
        if (precision$status == 'high_cv') flags <- c(FLAGS$high_cv, flags)
        if (identical(lin_status, 'nonlinear')) flags <- c(FLAGS$nonlinear, flags)
        out <- result[i[1], id_cols, drop = FALSE]
        out$n.samples <- if (is.null(samples)) NA_integer_ else length(unique(samples[i]))
        out$n <- length(i)
        out$n.quantified <- sum(!is.na(result$conc[i]))
        out$n.included <- length(used)
        out$mean <- if (length(conc) > 0) mean(conc) else NA_real_
        out$sd <- if (length(conc) >= 2) stats::sd(conc) else NA_real_
        out$cv <- precision$cv
        out$min <- if (length(conc) > 0) min(conc) else NA_real_
        out$max <- if (length(conc) > 0) max(conc) else NA_real_
        out$cv.limit <- precision$limit
        out$cv.status <- precision$status
        out$cv.dilution <- if (all(is.na(lin_cv))) NA_real_ else max(lin_cv, na.rm = TRUE)
        out$cv.dilution.limit <- criteria$dilution_cv
        out$linearity.status <- lin_status
        out$flag <- if (length(flags) == 0) FLAGS$ok else paste(flags, collapse = '; ')
        out
    })
    out <- do.call(rbind, rows)
    rownames(out) <- NULL
    out
}


#' Value Columns of the Summary of Samples
#'
#' The columns of [summarise_samples()] that are not the grouping columns.
#'
#' @return Character vector.
#' @keywords internal
sample_value_columns <- function() {
    c('n.samples', 'n', 'n.quantified', 'n.included', 'mean', 'sd', 'cv', 'min', 'max', 'cv.limit', 'cv.status',
      'cv.dilution', 'cv.dilution.limit', 'linearity.status', 'flag', 'sources')
}


#' Value Columns of the Dilution Linearity
#'
#' The columns of [dilution_linearity()] that are not the keys of a sample.
#'
#' @return Character vector.
#' @keywords internal
dilution_value_columns <- function() c('dilution', 'n', 'n.quantified', 'mean', 'overall', 'deviation', 'cv', 'pass')


#' Dilution Linearity
#'
#' For each sample measured at two or more dilutions, compares the
#' dilution-corrected mean concentration at each dilution with the mean over
#' all dilutions and computes the CV across dilutions.
#'
#' @param samples Output of [summarise_samples()] with a `dilution` column.
#' @param criteria See [qc_criteria()].
#' @param key_cols Columns identifying a sample; by default `sample.name` and
#'   `sample.date`.
#'
#' @return A data.frame with the `key_cols`, `dilution`, `n` and
#'   `n.quantified` (wells of the sample at the dilution, summed over the
#'   rows of `samples`), `mean` (at the dilution), `overall` (the mean over
#'   the dilutions of the sample), `deviation` (% of `mean` from `overall`),
#'   `cv` (% across dilutions) and `pass`; `NULL` if no sample has several
#'   dilutions.
#' @export
dilution_linearity <- function(samples, criteria = qc_criteria(), key_cols = NULL) {
    if (is.null(samples) || !'dilution' %in% names(samples)) return(NULL)
    if (is.null(key_cols)) key_cols <- intersect(c('sample.name', 'sample.date'), names(samples))
    if (length(key_cols) == 0 || !all(key_cols %in% names(samples))) return(NULL)
    key <- row_keys(samples, key_cols)
    rows <- lapply(unique(key), function(k) {
        all_rows <- samples[key == k, , drop = FALSE]
        s <- all_rows[!is.na(all_rows$mean), , drop = FALSE]
        if (length(unique(s$dilution)) < 2) return(NULL)
        by_dil <- stats::aggregate(s$mean, list(dilution = s$dilution), mean)
        overall <- mean(by_dil$x)
        dev <- 100 * (by_dil$x - overall) / overall
        cv <- cv_percent(by_dil$x)
        # Wells behind each mean, including the rows without a quantified well
        count <- function(col) {
            if (!col %in% names(all_rows)) return(rep(NA_integer_, nrow(by_dil)))
            vapply(by_dil$dilution, function(x) as.integer(sum(all_rows[[col]][all_rows$dilution %in% x])), 0L)
        }
        out <- s[rep(1, nrow(by_dil)), key_cols, drop = FALSE]
        out$dilution <- by_dil$dilution
        out$n <- count('n')
        out$n.quantified <- count('n.quantified')
        out$mean <- by_dil$x
        out$overall <- overall
        out$deviation <- dev
        out$cv <- cv
        out$pass <- all(within_limit(dev, criteria$dilution_bias)) && !exceeds_limit(cv, criteria$dilution_cv)
        out
    })
    out <- do.call(rbind, rows)
    if (is.null(out)) return(NULL)
    rownames(out) <- NULL
    out
}


#' Samples Whose Dilutions Cannot Be Compared
#'
#' Samples measured at two or more dilutions of which fewer than two have
#' wells used in the result.
#'
#' @param samples Technical replicate sets (see [summarise_samples()]).
#' @param dilution Output of [dilution_linearity()], or `NULL`.
#' @param key_cols Columns identifying a sample.
#'
#' @return A data.frame with the `key_cols`, or `NULL` for none.
#' @keywords internal
dilution_not_assessable <- function(samples, dilution, key_cols) {
    key <- function(x) row_keys(x, key_cols)
    keys <- key(samples)
    n_dilutions <- tapply(samples$dilution, keys, function(x) length(unique(x)))
    several <- names(n_dilutions)[n_dilutions >= 2]
    lost <- setdiff(several, if (!is.null(dilution)) key(dilution))
    if (length(lost) == 0) return(NULL)
    out <- unique(samples[keys %in% lost, key_cols, drop = FALSE])
    rownames(out) <- NULL
    out
}


#' Dilutions of the Samples Compared, Row by Row
#'
#' The rows of [dilution_linearity()], then, for the same samples and those of
#' [dilution_not_assessable()], the dilutions measured but not compared: those
#' without a value and, for a sample with a single dilution with values, that
#' dilution too. Without them a dilution measured below the range could not be
#' told from a dilution not measured.
#'
#' @param dilution Output of [dilution_linearity()], or `NULL`.
#' @param dilution_na Output of [dilution_not_assessable()], or `NULL`.
#' @param samples Technical replicate sets, one per sample and dilution
#'   (`sets` of [assess_samples()]), or `NULL` for the rows of `dilution`
#'   only.
#' @param key_cols Columns identifying a sample.
#'
#' @return A data.frame with the `key_cols`, `dilution`, `n`, `n.quantified`,
#'   `mean`, `overall`, `deviation` (`NA` for the dilutions not compared),
#'   `flag` (the flags of the sets at a dilution not compared) and `compared`;
#'   the samples in the order of `dilution`, then of `dilution_na`, each by
#'   increasing dilution. `NULL` for no row.
#' @keywords internal
dilution_detail_rows <- function(dilution, dilution_na, samples, key_cols) {
    pick <- function(x, col, default) if (col %in% names(x)) x[[col]] else rep(default, nrow(x))
    rows <- NULL
    if (!is.null(dilution) && nrow(dilution) > 0) {
        rows <- dilution[key_cols]
        rows$dilution <- dilution$dilution
        rows$n <- pick(dilution, 'n', NA_integer_)
        rows$n.quantified <- pick(dilution, 'n.quantified', NA_integer_)
        rows$mean <- dilution$mean
        rows$overall <- dilution$overall
        rows$deviation <- dilution$deviation
        rows$flag <- NA_character_
        rows$compared <- TRUE
    }
    order_keys <- unique(c(if (!is.null(dilution)) row_keys(dilution, key_cols),
                           if (!is.null(dilution_na)) row_keys(dilution_na, key_cols)))
    if (!is.null(samples) && length(order_keys) > 0 && all(c(key_cols, 'dilution') %in% names(samples))) {
        s <- samples[row_keys(samples, key_cols) %in% order_keys, , drop = FALSE]
        done <- if (!is.null(rows)) row_keys(rows, c(key_cols, 'dilution')) else character(0)
        s <- s[!row_keys(s, c(key_cols, 'dilution')) %in% done, , drop = FALSE]
        if (nrow(s) > 0) {
            group <- row_keys(s, c(key_cols, 'dilution'))
            extra <- do.call(rbind, lapply(split(seq_len(nrow(s)), factor(group, levels = unique(group))), function(i) {
                out <- s[i[1], c(key_cols, 'dilution'), drop = FALSE]
                means <- s$mean[i][!is.na(s$mean[i])]
                flags <- pick(s, 'flag', NA_character_)[i]
                flags <- unique(unlist(strsplit(flags[!is.na(flags)], '; ', fixed = TRUE)))
                out$n <- as.integer(sum(pick(s, 'n', NA_integer_)[i]))
                out$n.quantified <- as.integer(sum(pick(s, 'n.quantified', NA_integer_)[i]))
                out$mean <- if (length(means) > 0) mean(means) else NA_real_
                out$overall <- NA_real_
                out$deviation <- NA_real_
                out$flag <- if (length(flags) > 0) paste(flags, collapse = '; ') else NA_character_
                out$compared <- FALSE
                out
            }))
            rows <- if (is.null(rows)) extra else rbind(rows, extra)
        }
    }
    if (is.null(rows) || nrow(rows) == 0) return(NULL)
    rows <- rows[order(match(row_keys(rows, key_cols), order_keys), rows$dilution), , drop = FALSE]
    rownames(rows) <- NULL
    rows
}


#' Agreement Between Dilutions for Each Well
#'
#' @param result Well-level sample results.
#' @param dilution Output of [dilution_linearity()], or `NULL`.
#' @param dilution_na Output of [dilution_not_assessable()], or `NULL`.
#' @param key_cols Columns identifying a sample (see [sample_key_columns()]).
#'
#' @return A data.frame, one row per well of `result`: `status` of its sample
#'   (`"linear"`, `"nonlinear"`, `"not_assessable"`, or `NA` for a sample at
#'   one dilution) and `cv` (% between the dilutions of the sample).
#' @keywords internal
well_linearity <- function(result, dilution = NULL, dilution_na = NULL, key_cols = character(0)) {
    status <- rep(NA_character_, nrow(result))
    cv <- rep(NA_real_, nrow(result))
    if (length(key_cols) > 0) {
        keys <- row_keys(result, key_cols)
        if (!is.null(dilution)) {
            hit <- match(keys, row_keys(dilution, key_cols))
            found <- !is.na(hit)
            status[found] <- ifelse(dilution$pass[hit[found]], 'linear', 'nonlinear')
            cv[found] <- dilution$cv[hit[found]]
        }
        if (!is.null(dilution_na)) status[keys %in% row_keys(dilution_na, key_cols)] <- 'not_assessable'
    }
    data.frame(status = status, cv = cv)
}


#' Quality Assessment of Samples
#'
#' Three operations on different sets of wells:
#' * the precision of the replicates within a technical set: a sample at one
#'   dilution with one well code (see [technical_sets()], [group_precision()]);
#' * the agreement between the dilutions of a sample (see
#'   [sample_key_columns()], [dilution_linearity()]);
#' * the descriptive statistics of the rows of the result summary, the groups
#'   of `group_vars`, with the worst precision and agreement of their sets and
#'   samples (see [summarise_samples()]).
#'
#' The grouping arranges the summary only: the first two, the wells used in
#' the result and the warnings do not depend on it. Only the wells of the
#' sample result enter them (see [included_wells()]).
#'
#' @param result Well-level sample results from [calculate()].
#' @param range Quantification range.
#' @param criteria See [qc_criteria()].
#' @param group_vars Columns defining a row of the summary; `NULL` for one row
#'   per technical replicate set (see [replicate_groups()]).
#'
#' @return A list with `samples` (see [summarise_samples()]), `sets` (the
#'   technical replicate sets, one per sample and dilution, whatever
#'   `group_vars`: the dilutions measured, see [dilution_detail_rows()]),
#'   `dilution` (see [dilution_linearity()]), `dilution_na` (see
#'   [dilution_not_assessable()]),
#'   `included` (see [included_wells()], in the order of `result`) and
#'   `warnings` (list of messages).
#' @export
assess_samples <- function(result, range = NULL, criteria = qc_criteria(), group_vars = NULL) {
    if (is.null(result) || nrow(result) == 0) {
        return(list(samples = NULL, sets = NULL, dilution = NULL, dilution_na = NULL, included = logical(0),
                    warnings = list()))
    }
    # The technical replicate sets: their precision, and the means compared between dilutions
    sets <- summarise_samples(result, range, criteria)
    key_cols <- sample_key_columns(result)
    dilution <- NULL
    dilution_na <- NULL
    if ('dilution' %in% names(result) && length(key_cols) > 0) {
        dilution <- dilution_linearity(sets, criteria, key_cols)
        dilution_na <- dilution_not_assessable(sets, dilution, key_cols)
    }
    linearity <- well_linearity(result, dilution, dilution_na, key_cols)
    samples <- summarise_samples(result, range, criteria, group_vars, linearity)

    warnings <- list()
    n_cv <- sum(sets$cv.status == 'high_cv')
    if (n_cv > 0) warnings <- c(warnings, list(lin_message('quality.warn_cv', n = n_cv)))
    if (!is.null(dilution) && any(!dilution$pass)) {
        n_bad <- nrow(unique(dilution[!dilution$pass, key_cols, drop = FALSE]))
        warnings <- c(warnings, list(lin_message('quality.warn_dilution', n = n_bad)))
    }
    counts <- replicate_counts(result)
    n_single <- length(unique(counts$set[counts$n.set >= 2 & counts$n.usable == 1]))
    if (n_single > 0) {
        key <- if (identical(criteria$single_replicate, 'withhold')) 'quality.warn_withheld' else 'quality.warn_single'
        warnings <- c(warnings, list(lin_message(key, n = n_single)))
    }
    split <- technical_split(result)
    if (!is.null(split)) {
        warnings <- c(warnings, list(lin_message('quality.warn_split', n = split$n,
                                                 columns = paste(split$columns, collapse = ', '))))
    }
    list(samples = samples, sets = sets, dilution = dilution, dilution_na = dilution_na,
         included = included_wells(result, criteria), warnings = warnings)
}


#' Exploratory Values Beyond the Sample Result
#'
#' @param result Well-level sample results.
#'
#' @return `TRUE` when a well has a value in `conc.est` and none in `conc`
#'   (an extrapolated or a substituted value, or a value of a calibration not
#'   accepted, see [well_values()]).
#' @keywords internal
has_estimates <- function(result) {
    !is.null(result) && all(c('conc', 'conc.est') %in% names(result)) &&
        any(!is.na(result$conc.est) & is.na(result$conc))
}


#' Quality Assessment of the Exploratory Values
#'
#' The assessment of [assess_samples()] on every value of the wells
#' (`conc.est`) instead of the sample result: the precision of the technical
#' replicates and the agreement between dilutions, with the limits of the
#' method for reference. Every value from the curve enters it (the rule
#' `"withhold"` does not apply), and it gives no warnings: the values are not
#' reported. Substituted values do not enter it: a constant would show
#' replicates without spread and, multiplied by the dilution factor, a trend
#' across the dilutions that the signal does not have.
#'
#' @inheritParams assess_samples
#'
#' @return As [assess_samples()], with `samples` (one row per technical
#'   replicate set) having the column `sources`: the number of wells of each
#'   origin of the values, substituted ones included (e.g. `"2 Interp + 1
#'   Subst"`, see [value_source_labels()]). `NULL` without exploratory values
#'   (see [has_estimates()]).
#' @export
assess_estimates <- function(result, range = NULL, criteria = qc_criteria()) {
    if (!has_estimates(result)) return(NULL)
    values <- result
    values$conc <- result$conc.est
    if ('value.source' %in% names(result)) {
        values$conc[result$value.source %in% value_sources()$substituted] <- NA_real_
    }
    criteria$single_replicate <- 'report'
    out <- assess_samples(values, range, criteria)
    if (!is.null(out$samples) && 'value.source' %in% names(result)) {
        labels <- value_source_labels()
        sets <- technical_sets(result)
        source <- unname(labels[result$value.source])
        out$samples$sources <- vapply(unique(sets), function(s) {
            counts <- table(factor(source[sets == s], levels = unname(labels)))
            counts <- counts[counts > 0]
            paste(counts, names(counts), collapse = ' + ')
        }, '')
    }
    out$warnings <- list()
    out
}


#' Message Keys of the Sample Assessment
#'
#' Warnings about the replicates and the dilutions of the samples; the app
#' shows them in the result summary.
#'
#' @return Character vector of dictionary keys.
#' @keywords internal
sample_warning_keys <- function() {
    c('quality.warn_cv', 'quality.warn_dilution', 'quality.warn_single', 'quality.warn_withheld', 'quality.warn_split')
}


#' Assess Quality Controls
#'
#' @param qc Well-level QC results from [calculate()].
#' @param range Quantification range.
#' @param criteria See [qc_criteria()].
#'
#' @return A list with `levels` (one row per QC: `id`, `nominal`, `n`,
#'   `n.pass`, `mean`, `cv`, `bias`, `bias.limit`, `pass`), `wells` (the QC
#'   wells with `bias` and `pass`) and `accepted` (the QC rule).
#' @keywords internal
assess_qc <- function(qc, range, criteria = qc_criteria()) {
    if (is.null(qc) || nrow(qc) == 0) return(NULL)
    # QC wells without a code are grouped by their nominal concentration
    by_nominal <- paste('QC', qc$nominal)
    if (!'id' %in% names(qc)) qc$id <- by_nominal
    qc$id[is.na(qc$id)] <- by_nominal[is.na(qc$id)]
    qc$bias.limit <- ifelse(near_edge(qc$nominal, range, criteria$edge),
                            criteria$qc_bias_edge, criteria$qc_bias)
    qc$bias <- 100 * (qc$conc - qc$nominal) / qc$nominal
    qc$pass <- within_limit(qc$bias, qc$bias.limit)
    levels <- do.call(rbind, lapply(unique(qc$id), function(i) {
        q <- qc[qc$id == i, ]
        m <- if (all(is.na(q$conc))) NA_real_ else mean(q$conc, na.rm = TRUE)
        data.frame(id = i, nominal = q$nominal[1], n = nrow(q), n.pass = sum(q$pass),
                   mean = m, cv = cv_percent(q$conc), bias = 100 * (m - q$nominal[1]) / q$nominal[1],
                   bias.limit = q$bias.limit[1],
                   pass = sum(q$pass) / nrow(q) >= criteria$qc_level_fraction - 1e-9)
    }))
    accepted <- mean(qc$pass) >= criteria$qc_fraction - 1e-9 && all(levels$pass)
    list(levels = levels, wells = qc, accepted = accepted)
}


#' Quality Assessment of a Run
#'
#' Combines the calibration acceptance, the QC rule, replicate precision,
#' dilution linearity and the quality of the curve into a verdict.
#'
#' @param fit A `lin_fit` object.
#' @param standards,calibration Outputs of [assess_standards()] and
#'   `calibration_acceptance()`.
#' @param result,qc Well-level sample and QC results.
#' @param range Quantification range.
#' @param lack_of_fit Output of [lack_of_fit()].
#' @param criteria See [qc_criteria()].
#' @param background Status of the background (see [background_summary()]):
#'   `"unavailable"` suspends the verdict, the only reason given is then the
#'   missing background (the other criteria are assessed on the OD as
#'   measured and would mislead).
#'
#' @return A list with `standards`, `calibration`, `samples`, `sets`,
#'   `dilution`, `dilution_na` (see [assess_samples()]), `qc`, `curve` (R2, residual SE, lack-of-fit p) , `accepted` (logical),
#'   `background` (the status) and `reasons` (list of `lin_message`
#'   explaining a rejection or warnings).
#' @keywords internal
assess_run <- function(fit, standards, calibration, result, qc, range, lack_of_fit,
                       criteria = qc_criteria(), background = 'ok') {
    sample_assessment <- assess_samples(result, range, criteria)
    samples <- sample_assessment$samples
    dilution <- sample_assessment$dilution
    qc_assessment <- assess_qc(qc, range, criteria)

    res <- fit$y - curve_fun(fit, fit$x)
    curve <- list(r2 = 1 - sum(res^2) / sum((fit$y - mean(fit$y))^2),
                  sigma = fit$sigma, lof_p = lack_of_fit$p)

    reasons <- list()
    if (!calibration$accepted) {
        reasons <- c(reasons, list(lin_message('quality.reason_calibration', n = calibration$n_pass,
                                               total = calibration$n_levels, needed = calibration$n_needed)))
    }
    if (!is.null(qc_assessment) && !qc_assessment$accepted) {
        reasons <- c(reasons, list(lin_message('quality.reason_qc')))
    }
    if (identical(background, 'unavailable')) reasons <- list(lin_message('quality.reason_background'))
    accepted <- length(reasons) == 0

    warnings <- sample_assessment$warnings
    if (identical(calibration$status, 'accepted_no_cv')) {
        warnings <- c(warnings, list(lin_message('quality.warn_cv_not_assessed', n_cv = calibration$n_cv,
                                                 needed = calibration$n_cv_needed, n = calibration$n_no_cv)))
    }
    # R2 is descriptive: no criterion of the methods is set on it, so it gives no warning
    if (identical(background, 'unavailable')) warnings <- list()

    list(standards = standards, calibration = calibration, samples = samples, sets = sample_assessment$sets,
         dilution = dilution, dilution_na = sample_assessment$dilution_na, qc = qc_assessment, curve = curve, accepted = accepted, background = background, reasons = reasons,
         warnings = warnings, criteria = criteria)
}

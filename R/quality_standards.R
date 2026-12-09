# Quality of the standards: CV, closeness to the ends of the range, assessment of each standard level
# and acceptance of the calibration as a whole.
# Key: cv_percent(), near_edge(), assess_standards(), calibration_acceptance().
# Called by calculate() (calibration.R) and assess_run() (quality.R); verdict shown by verdict.R.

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

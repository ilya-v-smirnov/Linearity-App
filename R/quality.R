# Assessment of a whole run: quality controls and the overall verdict combining standards, calibration,
# samples, QC and lack of fit.
# Key: assess_qc(), assess_run(). Called by calculate() (calibration.R); criteria in criteria.R.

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
#'   `dilution`, `dilution_na` (see [assess_samples()]), `qc`, `curve` (R2,
#'   residual SE, lack-of-fit p), `accepted` (logical), `background` (the status) and `reasons` (list of `lin_message`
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
         dilution = dilution, dilution_na = sample_assessment$dilution_na, qc = qc_assessment, curve = curve,
         accepted = accepted, background = background, reasons = reasons,
         warnings = warnings, criteria = criteria)
}

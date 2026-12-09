# Quality of the samples: summary of sample replicates, assessment of samples and of exploratory values
# (conc.est), message keys of the sample assessment.
# Key: summarise_samples(), assess_samples(), has_estimates(), assess_estimates(), sample_warning_keys().
# Uses replicates.R and dilution.R; shown on the Summary step (mod_summary.R).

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

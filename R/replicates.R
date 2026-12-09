# Replicate structure of the results: value vs attribute columns of a well, keys of samples and technical
# sets, replicate groups, counts of planned/usable wells, design of the experiment, precision of a group.
# Key: well_value_columns(), sample_keys(), replicate_groups(), replicate_counts(), sample_design(),
# included_wells(), group_precision(). Used by quality_samples.R, dilution.R and the summary/results modules.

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

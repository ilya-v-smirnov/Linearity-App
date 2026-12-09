# Dilution linearity of samples: agreement between dilutions of a sample, samples that cannot be compared,
# row-by-row detail and per-well agreement.
# Key: dilution_linearity(), dilution_not_assessable(), dilution_detail_rows(), well_linearity().
# Called by assess_samples() (quality_samples.R); plotted by plot_dilution_linearity() (sample_plots.R).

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

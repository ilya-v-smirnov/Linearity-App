# Display helpers of the Standard curve step (also used by the report): labels of blank rules and
# weights, model comparison table, exclusion reasons and table, model equation, refit tab.
# Key: blank_rule_text(), weight_labels(), comparison_table(), exclusions_table(), model_equation_ui(),
# model_equation_text(), toggle_refit_tab(). Used by mod_curve.R, mod_report.R, report.R.

#' Translated Labels of the Rules for a Signal at the Background
#'
#' @param rules Rule codes (see [blank_rules()]).
#' @param lang Language code.
#'
#' @return Character vector of labels named by the codes.
#' @keywords internal
blank_rule_labels <- function(rules = blank_rules(), lang = 'en') {
    stats::setNames(vapply(paste0('blank.rule_', rules), tr, '', lang = lang), rules)
}


#' Rule for a Signal at the Background as Text
#'
#' For the parameters of the report.
#'
#' @param result Output of [calculate()].
#' @param lang Language code.
#'
#' @return A character string, or `NULL` on log10 scales, where the rule does
#'   not apply.
#' @keywords internal
blank_rule_text <- function(result, lang = 'en') {
    if (is.null(result$at_blank) || isTRUE(result$fit$log_scale)) return(NULL)
    unname(blank_rule_labels(result$at_blank, lang))
}


#' Translated Labels of Weighting Schemes
#'
#' @param weights Weighting codes.
#' @param lang Language code.
#'
#' @return Character vector of labels.
#' @keywords internal
weight_labels <- function(weights, lang) {
    keys <- c('none' = 'none', '1/y' = 'inv_y', '1/y2' = 'inv_y2', '1/x' = 'inv_x',
              '1/x2' = 'inv_x2', 'power' = 'power')
    vapply(weights, function(w) tr(paste0('weights.', keys[[w]]), lang), '')
}


#' Comparison of Models for Display
#'
#' While all fitted models use the same wells the table is compact and marks
#' the model with the lowest AIC. A column with the number of standards
#' without a back-calculated concentration appears when a model has some
#' (the errors are those of the back-calculated standards). Otherwise it gets a column with the wells
#' used (`15/16`: wells in the fit / wells of the common set) instead of the
#' mark, and the attribute `note` explains the difference (see
#' [comparison_note()]). When a model cannot be fitted, a last column says
#' why (see [comparison_status()]).
#'
#' With `acceptance`, a last column gives the standard levels
#' passed by each model and the decision on its calibration (see
#' [model_acceptance()]).
#'
#' @param cmp Output of [compare_models()].
#' @param lang Language code.
#' @param acceptance Optional output of [model_acceptance()].
#'
#' @return A data.frame with translated column names and rounded values.
#' @keywords internal
comparison_table <- function(cmp, lang, acceptance = NULL) {
    fmt <- function(x, pattern) ifelse(is.na(x), '', sprintf(pattern, x))
    same <- same_wells(cmp)
    out <- data.frame(
        model = vapply(paste0('model_short.', cmp$model), tr, '', lang = lang),
        n.par = as.integer(cmp$n.par),
        wells = ifelse(is.na(cmp$n.used), '', paste0(cmp$n.used, '/', cmp$n.available)),
        failed = ifelse(is.na(cmp$n.failed) | cmp$n.failed == 0, '', as.character(cmp$n.failed)),
        AIC = fmt(cmp$AIC, '%.1f'),
        BIC = fmt(cmp$BIC, '%.1f'),
        R2 = fmt(cmp$R2, '%.4f'),
        mean = fmt(cmp$mean.abs.error, '%.1f'),
        max = fmt(cmp$max.abs.error, '%.1f'),
        # a no-break space: "< 0.001" stays on one line in a narrow column
        lof = vapply(cmp$lof.p, function(p) if (is.na(p)) '' else gsub(' ', '\u00a0', lof_p_text(p)), ''),
        rec = ifelse(cmp$lowest.aic, tr('compare.mark', lang), ''),
        note = comparison_status(cmp, lang),
        levels = acceptance_text(acceptance, cmp$model)
    )
    # Optional columns: the wells used when they differ (instead of the mark), failed inversions and
    # the reasons why a model is not fitted when there are any
    drop <- c(if (same) 'wells' else 'rec', if (is.null(acceptance)) 'levels', if (all(out$failed == '')) 'failed',
              if (all(out$note == '')) 'note')
    keys <- c(model = 'compare.model', n.par = 'compare.n_par', wells = 'compare.wells_used',
              failed = 'compare.n_failed', AIC = 'compare.aic', BIC = 'compare.bic', R2 = 'compare.r2',
              mean = 'compare.mean_error', max = 'compare.max_error', lof = 'compare.lof',
              rec = 'compare.lowest_aic', note = 'compare.note_column',
              levels = 'compare.levels_passed')
    out <- out[, setdiff(names(out), drop), drop = FALSE]
    names(out) <- vapply(keys[names(out)], tr, '', lang = lang)
    rownames(out) <- NULL
    attr(out, 'note') <- comparison_note(cmp, lang)
    out
}


#' Why a Compared Model Is Not Fitted
#'
#' @param cmp Output of [compare_models()].
#' @param lang Language code.
#'
#' @return Character vector, one text per model: empty for the fitted
#'   models, otherwise the reason (too few standard levels, with the numbers
#'   available and required, a fit that did not converge, coefficients that
#'   cannot be estimated or a fit that failed).
#' @keywords internal
comparison_status <- function(cmp, lang) {
    if (is.null(cmp$status)) return(rep('', nrow(cmp)))
    vapply(seq_len(nrow(cmp)), function(i) {
        switch(cmp$status[i],
               too_few_levels = tr('compare.too_few_levels', lang, n = cmp$n.levels[i],
                                   needed = cmp$n.levels.required[i]),
               not_converged = tr('compare.not_converged', lang),
               not_estimable = tr('compare.not_estimable', lang),
               fit_failed = tr('compare.fit_failed', lang),
               '')
    }, '')
}


#' Why the Compared Models Use Different Wells
#'
#' @param cmp Output of [compare_models()].
#' @param lang Language code.
#'
#' @return Text, or `NULL` if all fitted models use the same wells.
#' @keywords internal
comparison_note <- function(cmp, lang) {
    if (same_wells(cmp)) return(NULL)
    fitted <- !vapply(cmp$wells, is.null, logical(1))
    dropped <- vapply(cmp$dropped, function(k) paste(k, collapse = ', '), '')
    groups <- unique(dropped[fitted & nzchar(dropped)])
    lines <- vapply(groups, function(g) {
        models <- cmp$model[fitted & dropped == g]
        tr('compare.dropped_log', lang,
           models = paste(vapply(paste0('model_short.', models), tr, '', lang = lang), collapse = ', '),
           wells = g)
    }, '')
    paste(c(tr('compare.wells_differ', lang), lines), collapse = ' ')
}


#' Standard Reasons for Excluding a Standard Point
#'
#' @param lang Language code; `NULL` returns the codes.
#'
#' @return Codes, or translated labels named by the codes.
#' @keywords internal
exclusion_reasons <- function(lang = NULL) {
    codes <- c('outlier', 'pipetting', 'bubble', 'saturation', 'background')
    if (is.null(lang)) return(codes)
    stats::setNames(vapply(paste0('reason.', codes), tr, '', lang = lang), codes)
}


#' Reasons for Excluding a Background Well
#'
#' The reasons of [exclusion_reasons()] without signal saturation and a
#' signal at the background level, which do not apply to background wells.
#'
#' @return Codes.
#' @keywords internal
background_exclusion_reasons <- function() setdiff(exclusion_reasons(), c('saturation', 'background'))


#' Exclusions for Display
#'
#' @param ex A data.frame with `key`, `reason` and optionally `standard`,
#'   `conc`, `OD` (see the `exclusions` element of [calculate()]).
#' @param lang Language code.
#'
#' @return A data.frame with translated column names.
#' @keywords internal
exclusions_table <- function(ex, lang) {
    cols <- intersect(c('standard', 'key', 'conc', 'OD', 'reason'), names(ex))
    out <- ex[, cols, drop = FALSE]
    # Numbers as text: the tables would otherwise show two decimals
    if ('conc' %in% cols) out$conc <- ifelse(is.na(out$conc), '', as.character(signif(out$conc, 4)))
    if ('OD' %in% cols) out$OD <- ifelse(is.na(out$OD), '', sprintf('%.4f', out$OD))
    names(out) <- vapply(paste0('exclusion.', tolower(cols)), tr, '', lang = lang)
    out
}


#' Equation of a Calibration Model
#'
#' The equation of the fitted model with the names of the coefficients of
#' [get_coef_ci()] (`C` is the concentration, `OD` the background-subtracted
#' optical density). LRM and QRM are on log10 scales unless fitted on
#' untransformed values; LIN and QUAD on the original scale.
#'
#' @param fit A `lin_fit` object.
#'
#' @return A shiny tag.
#' @keywords internal
model_equation_ui <- function(fit) {
    # One HTML string: line breaks between tags would show as spaces in the equation
    v <- function(x) paste0('<i>', x, '</i>')
    log10 <- function(x) paste0('log<sub>10</sub>(', x, ')')
    frac <- function(num, den) {
        paste0('<span class="eq-frac"><span class="eq-num">', num, '</span><span class="eq-den">', den,
               '</span></span>')
    }
    dot <- ' \u00b7 '
    minus <- ' \u2212 '
    conc <- v('C')
    ratio <- paste0('(', conc, ' / ', v('c'), ')<sup>', v('b'), '</sup>')
    degree <- poly_degree(fit$model)
    u <- if (fit$log_scale) log10(conc) else conc
    u2 <- if (fit$log_scale) paste0('[', u, ']<sup>2</sup>') else paste0(u, '<sup>2</sup>')
    rhs <- switch(
        if (degree > 0) 'poly' else fit$model,
        'poly' = paste0(v('a'), ' + ', v('b'), dot, u, if (degree == 2) paste0(' + ', v('c'), dot, u2)),
        '4PL' = paste0(v('d'), ' + ', frac(paste0(v('a'), minus, v('d')), paste0('1 + ', ratio))),
        '5PL' = paste0(v('d'), ' + ', frac(paste0(v('a'), minus, v('d')),
                                           paste0('[1 + ', ratio, ']<sup>', v('g'), '</sup>')))
    )
    lhs <- if (fit$log_scale) log10(v('OD')) else v('OD')
    shiny::div(class = 'model-equation', shiny::HTML(paste0(lhs, ' = ', rhs)))
}


#' Equation of the Calibration Model as Text
#'
#' The equation of [model_equation_ui()] in plain text with Unicode
#' subscripts and superscripts, for the report.
#'
#' @param fit A `lin_fit` object.
#'
#' @return A character string.
#' @keywords internal
model_equation_text <- function(fit) {
    log10 <- function(x) paste0('log\u2081\u2080(', x, ')')
    u <- if (fit$log_scale) log10('C') else 'C'
    u2 <- if (fit$log_scale) paste0('[', u, ']\u00b2') else paste0(u, '\u00b2')
    degree <- poly_degree(fit$model)
    ratio <- '(C / c)\u1d47'
    rhs <- switch(
        if (degree > 0) 'poly' else fit$model,
        'poly' = paste0('a + b \u00b7 ', u, if (degree == 2) paste0(' + c \u00b7 ', u2)),
        '4PL' = paste0('d + (a \u2212 d) / (1 + ', ratio, ')'),
        '5PL' = paste0('d + (a \u2212 d) / [1 + ', ratio, ']\u1d4d')
    )
    paste0(if (fit$log_scale) log10('OD') else 'OD', ' = ', rhs)
}


#' Tab Comparing the Original and the Refitted Model
#'
#' Inserted after the model parameters when standard points are excluded and
#' removed when all of them are restored.
#'
#' @param session Session of the curve module.
#' @param show Insert (`TRUE`) or remove (`FALSE`) the tab.
#' @param lang Language code.
#'
#' @return Called for its side effect.
#' @keywords internal
toggle_refit_tab <- function(session, show, lang) {
    if (!show) return(bslib::nav_remove('tabs', 'refit', session = session))
    panel <- bslib::nav_panel(
        tr('effect.tab', lang), value = 'refit', icon = shiny::icon('code-compare'),
        # Panels inserted later are not wrapped in the body of the card like the others
        bslib::card_body(shiny::div(class = 'step-view', shiny::uiOutput(session$ns('effect'))))
    )
    bslib::nav_insert('tabs', panel, target = 'coefs', position = 'after', select = FALSE, session = session)
}

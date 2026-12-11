# Plots of the standard curve (ggplot2): themes, concentration axis, curve, residuals and bias of standards.
# Key: lin_theme(), report_theme(), plot_standard_curve(), plot_fitted_resid(), plot_bias(), get_plots().

#' Green of the Application
#'
#' The colour of the theme of the app (see [app_theme()]) and of the curves
#' of the plots, also in the report.
#'
#' @return A hexadecimal colour.
#' @keywords internal
brand_green <- function() '#188B2D'


#' Plot Theme of the Application
#'
#' A light grid, thin grey axes.
#'
#' @return A ggplot2 theme.
#' @keywords internal
lin_theme <- function() {
    ggplot2::theme_bw() +
        ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, size = 11, face = 'plain'),
                       axis.title = ggplot2::element_text(size = 14),
                       axis.text = ggplot2::element_text(size = 12, color = 'grey20'),
                       axis.ticks = ggplot2::element_line(colour = 'grey40', linewidth = 0.4),
                       panel.grid.major = ggplot2::element_line(colour = '#e4ece6', linewidth = 0.4),
                       panel.grid.minor = ggplot2::element_blank(),
                       strip.background = ggplot2::element_blank(),
                       panel.border = ggplot2::element_blank(),
                       axis.line = ggplot2::element_line(colour = 'grey40', linewidth = 0.4))
}


#' Plot Theme for the Word Report
#'
#' Smaller axis titles and labels.
#'
#' @return A ggplot2 theme.
#' @export
report_theme <- function() {
    ggplot2::theme(axis.title = ggplot2::element_text(size = 9, color = 'black'),
                   axis.text = ggplot2::element_text(size = 8, color = 'black'))
}


#' Design X-Axis Breaks for Logarithmic Data
#'
#' @param x Numeric vector.
#' @param round_par Number of significant digits for the break labels.
#'
#' @return Numeric vector of breaks.
#' @keywords internal
design_x_scale <- function(x, round_par = 3) {
    x <- x[!is.na(x)]
    log_x <- log10(x[x > 0])
    unique_x <- unique(log_x)
    if (length(unique_x) < 2) return(signif(10^unique_x, round_par))
    min_dist <- min(dist(unique_x))
    range_x <- range(unique_x)
    min_dist_perc <- min_dist * 100 / diff(range_x)
    if (length(unique_x) > 10 || min_dist_perc < 5) {
        return(signif(10^seq(range_x[1], range_x[2], length.out = 8), round_par))
    }
    unique(signif(10^unique_x, round_par))
}


#' Concentration Axis of the Plots
#'
#' @param result Output of [calculate()].
#'
#' @return A list with `log` (whether the concentration axis is logarithmic)
#'   and `breaks` (for a logarithmic axis).
#' @keywords internal
conc_axis <- function(result) {
    fit <- result$fit
    log_x <- !(poly_degree(fit$model) > 0 && !fit$log_scale)
    all_x <- c(result$standard_data$conc, result$exclusions$conc)
    list(log = log_x, breaks = if (log_x) design_x_scale(all_x) else NULL, range = range(all_x))
}


#' Plot Standard Curve with Fitted Model
#'
#' Standards used in the fit are shown as points, standards excluded by the
#' user as red crosses; the bounds of a monotonic interval set for a quadratic
#' curve as dotted lines. The concentration axis is logarithmic except for the
#' polynomial models on the original scale; the OD axis is logarithmic for models
#' fitted on log10 scales. With excluded points, the curve fitted on all
#' standards can be shown as a dashed line next to the refitted curve.
#'
#' @param result Output of [calculate()].
#' @param xtitle,ytitle Axis titles.
#' @param show_original Show the curve fitted on all standards (if there are
#'   exclusions).
#' @param lang Language of the legend.
#'
#' @return A ggplot2 object.
#' @keywords internal
plot_standard_curve <- function(result, xtitle = '', ytitle = '', show_original = TRUE, lang = 'en') {
    fit <- result$fit
    axis <- conc_axis(result)
    log_x <- axis$log
    std <- result$standard_data
    excl <- result$exclusions

    all_x <- c(std$conc, excl$conc)
    grid_x <- if (log_x) {
        exp(seq(log(min(all_x)), log(max(all_x)), length.out = 200))
    } else {
        seq(min(all_x), max(all_x), length.out = 200)
    }
    original <- if (show_original) result$original_fit
    curve <- data.frame(conc = grid_x, OD = curve_fun(fit, grid_x), line = 'refitted')
    if (!is.null(original)) {
        curve <- rbind(data.frame(conc = grid_x, OD = curve_fun(original, grid_x), line = 'original'), curve)
    }
    if (fit$log_scale) {
        curve <- curve[curve$OD > 0, ]
        excl <- excl[!is.na(excl$OD) & excl$OD > 0, ]
    }

    plot <-
        ggplot2::ggplot(std, ggplot2::aes(.data$conc, .data$OD)) +
        ggplot2::labs(x = xtitle, y = ytitle) +
        lin_theme()

    if (is.null(original)) {
        plot <- plot + ggplot2::geom_line(data = curve, colour = brand_green(), linewidth = 0.9)
    } else {
        # The original curve stays as a dashed line; the legend tells the curves apart
        labels <- c(original = tr('plot.curve_original', lang), refitted = tr('plot.curve_refitted', lang))
        plot <- plot +
            ggplot2::geom_line(data = curve, ggplot2::aes(colour = .data$line, linetype = .data$line),
                               linewidth = 0.75) +
            ggplot2::scale_colour_manual(values = c(original = 'grey45', refitted = brand_green()), labels = labels,
                                         name = NULL) +
            ggplot2::scale_linetype_manual(values = c(original = 'dashed', refitted = 'solid'), labels = labels,
                                           name = NULL) +
            ggplot2::theme(legend.position = 'inside', legend.position.inside = c(0.02, 0.98),
                           legend.justification = c(0, 1), legend.background = ggplot2::element_blank(),
                           legend.key = ggplot2::element_blank(), legend.key.width = ggplot2::unit(1.6, 'lines'),
                           legend.text = ggplot2::element_text(size = 10))
    }

    # The wells over the curve: a white outline sets replicates apart
    plot <- plot + ggplot2::geom_point(shape = 21, size = 2.4, stroke = 0.6, fill = brand_green(), colour = 'white')
    if (nrow(excl) > 0) {
        plot <- plot + ggplot2::geom_point(data = excl, shape = 4, size = 3, stroke = 1.2,
                                           color = 'red')
    }
    # Bounds of the monotonic interval set for a quadratic curve
    if (!is.null(fit$interval)) {
        plot <- plot + ggplot2::geom_vline(xintercept = fit$interval, linetype = 'dotted', colour = 'grey35')
    }
    if (log_x) {
        plot <- plot + ggplot2::scale_x_log10(breaks = axis$breaks, labels = as.character(axis$breaks))
    }
    if (fit$log_scale) {
        plot <- plot + ggplot2::scale_y_log10()
    }
    plot
}


#' Residuals of the Standard Wells
#'
#' The residuals of the wells of the fit and those of the wells excluded by
#' the user, against the same curve, on the scale of the fit (weighted for a
#' weighted fit; the weight of an excluded well comes from its own signal, as
#' for any point outside the fit). An excluded well without a residual (no
#' positive signal on a log scale) is left out.
#'
#' @param result Output of [calculate()].
#'
#' @return A data.frame with `key`, `conc`, `y` (the residual shown) and
#'   `excluded`.
#' @keywords internal
resid_points <- function(result) {
    fit <- result$fit
    weighted <- fit$weights != 'none'
    used <- fit_residuals(fit)
    keys <- if (is.null(fit$keys)) rep(NA_character_, nrow(used)) else fit$keys
    out <- data.frame(key = keys, conc = used$conc, y = if (weighted) used$wresid else used$resid,
                      excluded = rep(FALSE, nrow(used)))
    ex <- result$exclusions
    if (is.null(ex) || nrow(ex) == 0) return(out)
    ok <- !is.na(ex$OD) & !is.na(ex$conc) & (!fit$log_scale | ex$OD > 0)
    ex <- ex[ok, , drop = FALSE]
    if (nrow(ex) == 0) return(out)
    resid <- fit_scale(fit, ex$OD) - fit_scale(fit, curve_fun(fit, ex$conc))
    if (weighted) resid <- sqrt(fit$weight_fun(ex$conc, ex$OD) / fit$w_scale) * resid
    out <- rbind(out, data.frame(key = ex$key, conc = ex$conc, y = resid, excluded = rep(TRUE, nrow(ex))))
    out[is.finite(out$y), , drop = FALSE]
}


#' Bias of the Back-Calculated Standard Wells
#'
#' The signed bias (%) of every well of the fit with a back-calculated
#' concentration and of every well excluded by the user, back-calculated
#' through the same curve. A well without a back-calculated concentration is
#' left out.
#'
#' @param result Output of [calculate()].
#'
#' @return A data.frame with `key`, `conc`, `bias` and `excluded`.
#' @keywords internal
bias_points <- function(result) {
    fit <- result$fit
    bc <- back_calculate(fit)
    out <- data.frame(key = bc$key, conc = bc$conc, bias = bc$recovery - 100, excluded = rep(FALSE, nrow(bc)))
    ex <- result$exclusions
    if (!is.null(ex) && nrow(ex) > 0) {
        ex <- ex[!is.na(ex$OD) & !is.na(ex$conc) & (!fit$log_scale | ex$OD > 0), , drop = FALSE]
        if (nrow(ex) > 0) {
            calc <- inverse_fun(fit, ex$OD)
            out <- rbind(out, data.frame(key = ex$key, conc = ex$conc, bias = 100 * calc / ex$conc - 100,
                                         excluded = rep(TRUE, nrow(ex))))
        }
    }
    out[!is.na(out$bias) & is.finite(out$bias), , drop = FALSE]
}


#' Plot Residuals vs. Concentration
#'
#' Residuals are on the scale of the fit; weighted residuals are shown for
#' weighted fits. The wells excluded by the user are red crosses, as on the
#' standard curve (see [resid_points()]). The concentration axis is the same
#' as on the standard curve (see [plot_standard_curve()]).
#'
#' @param result Output of [calculate()].
#' @param xtitle Title of the concentration axis.
#' @param lang Language of the residual axis title.
#'
#' @return A ggplot2 object.
#' @keywords internal
plot_fitted_resid <- function(result, xtitle = '', lang = 'en') {
    fit <- result$fit
    axis <- conc_axis(result)
    points <- resid_points(result)
    data <- points[!points$excluded, , drop = FALSE]
    excluded <- points[points$excluded, , drop = FALSE]
    weighted <- fit$weights != 'none'

    plot <-
        ggplot2::ggplot(data, ggplot2::aes(.data$conc, .data$y)) +
        ggplot2::geom_hline(yintercept = 0, linetype = 'dashed', colour = 'grey40', linewidth = 0.5) +
        ggplot2::labs(x = xtitle,
                      y = tr(if (weighted) 'plot.weighted_residuals' else 'plot.residuals', lang)) +
        lin_theme()

    if (length(unique(data$conc)) > 3) {
        plot <- plot + ggplot2::geom_smooth(method = 'loess', formula = y ~ x, colour = brand_green(),
                                            se = FALSE, span = 2, linewidth = 0.75)
    }
    plot <- plot + ggplot2::geom_point(shape = 21, size = 2.4, stroke = 0.6, fill = brand_green(), colour = 'white')
    # The wells excluded by the user, as on the standard curve; they take no part in the smooth line
    if (nrow(excluded) > 0) {
        plot <- plot + ggplot2::geom_point(data = excluded, shape = 4, size = 3, stroke = 1.2, colour = 'red')
    }
    if (axis$log) {
        plot <- plot + ggplot2::scale_x_log10(breaks = axis$breaks, labels = as.character(axis$breaks),
                                              limits = axis$range)
    } else {
        plot <- plot + ggplot2::scale_x_continuous(limits = axis$range)
    }
    plot
}


#' Bias of the Back-Calculated Standards vs. Concentration
#'
#' Where the curve over- or underestimates: the signed bias (%) of every
#' well of the fit with a back-calculated concentration (grey points, circled
#' in red beyond the limit of their level; the wells excluded by the user,
#' back-calculated through the curve, as red crosses, see [bias_points()]),
#' the mean bias of each level
#' (diamonds: green when the level is accepted, red when its mean bias exceeds
#' the limit, white with a red outline when it is rejected for another reason;
#' "CV" above a rejected level whose CV exceeds the limit) and the limits
#' applied to the levels (dashed: the allowed bias, wider at the boundary
#' calibrators). Every level of the plate plan stays on the concentration
#' axis: a level without a back-calculated well has no bias to show, so it
#' is labelled at the bottom of the panel with its count against the plan
#' ("0/2 calculated") rather than placed on the line of zero bias. The
#' concentration axis is the same as on the standard curve (see
#' [conc_axis()]), extended to the levels of the plan.
#'
#' @param result Output of [calculate()].
#' @param xtitle Title of the concentration axis.
#' @param lang Language of the axis title and the labels.
#'
#' @return A ggplot2 object; without any back-calculated well, a panel that
#'   says the bias is unavailable.
#' @keywords internal
plot_bias <- function(result, xtitle = '', lang = 'en') {
    points <- bias_points(result)
    wells <- points[!points$excluded, c('conc', 'bias'), drop = FALSE]
    excluded <- points[points$excluded, , drop = FALSE]
    rownames(wells) <- NULL
    if (nrow(wells) == 0) {
        return(ggplot2::ggplot() +
               ggplot2::annotate('text', x = 0, y = 0, label = tr('plot.bias_unavailable', lang),
                                 size = 4, colour = '#c62828') +
               ggplot2::theme_void())
    }
    st <- result$quality$standards
    st <- st[order(st$conc), , drop = FALSE]
    # Levels of the plan without a back-calculated well: a count at the bottom, not a point at zero bias
    uncalculated <- st[st$n.calc == 0, , drop = FALSE]
    uncalculated$y <- rep(-Inf, nrow(uncalculated))
    uncalculated$label <- vapply(seq_len(nrow(uncalculated)), function(i) {
        tr('plot.bias_uncalculated', lang, n = uncalculated$n.calc[i], planned = uncalculated$n.planned[i])
    }, character(1))
    means <- st[!is.na(st$bias), , drop = FALSE]
    # Red where the mean bias is the failure; a white diamond where the level fails by another criterion
    means$state <- ifelse(means$pass, 'pass', ifelse(exceeds_limit(means$bias, means$bias.limit), 'fail', 'other'))
    cv_failed <- means[!means$pass & exceeds_limit(means$calc.cv, means$cv.limit), , drop = FALSE]
    limits <- data.frame(conc = st$conc, upper = st$bias.limit, lower = -st$bias.limit)
    # Wells beyond the limit of their level, as in the table of individual points
    beyond <- wells[exceeds_limit(wells$bias, st$bias.limit[match(wells$conc, st$conc)]), , drop = FALSE]
    axis <- conc_axis(result)
    axis$range <- range(c(axis$range, st$conc))

    plot <-
        ggplot2::ggplot(wells, ggplot2::aes(.data$conc, .data$bias)) +
        ggplot2::geom_hline(yintercept = 0, colour = 'grey40') +
        ggplot2::geom_step(data = limits, ggplot2::aes(.data$conc, .data$upper), direction = 'mid',
                           linetype = 'dashed', colour = 'grey30') +
        ggplot2::geom_step(data = limits, ggplot2::aes(.data$conc, .data$lower), direction = 'mid',
                           linetype = 'dashed', colour = 'grey30') +
        ggplot2::geom_point(size = 1.8, alpha = 0.5, colour = 'grey20') +
        ggplot2::geom_point(data = means, ggplot2::aes(.data$conc, .data$bias, fill = .data$state,
                                                       colour = .data$state),
                            shape = 23, size = 3.2, stroke = 0.8) +
        ggplot2::geom_point(data = beyond, shape = 1, size = 3.4, stroke = 0.8, colour = '#c62828') +
        ggplot2::geom_text(data = cv_failed, ggplot2::aes(.data$conc, .data$bias), label = 'CV', vjust = -1.3,
                           size = 3, colour = '#c62828') +
        ggplot2::geom_text(data = uncalculated, ggplot2::aes(.data$conc, .data$y, label = .data$label),
                           inherit.aes = FALSE, angle = 90, hjust = -0.1, size = 4, colour = '#c62828') +
        ggplot2::scale_fill_manual(values = c(pass = '#1b5e20', fail = '#c62828', other = 'white'), guide = 'none') +
        ggplot2::scale_colour_manual(values = c(pass = 'black', fail = 'black', other = '#c62828'), guide = 'none') +
        ggplot2::labs(x = xtitle, y = tr('plot.bias', lang)) +
        lin_theme()
    # The wells excluded by the user, back-calculated through the curve, as on the standard curve; they take
    # no part in the means of the levels
    if (nrow(excluded) > 0) {
        plot <- plot + ggplot2::geom_point(data = excluded, ggplot2::aes(.data$conc, .data$bias), shape = 4,
                                           size = 3, stroke = 1.2, colour = 'red')
    }
    if (axis$log) {
        plot <- plot + ggplot2::scale_x_log10(breaks = axis$breaks, labels = as.character(axis$breaks),
                                              limits = axis$range)
    } else {
        plot <- plot + ggplot2::scale_x_continuous(limits = axis$range)
    }
    plot
}


#' Standard Curve and Residual Plots
#'
#' @param result Output of [calculate()].
#' @param xtitle,ytitle Axis titles of the standard curve.
#' @param plot.theme Optional ggplot2 theme added to both plots.
#' @param lang Language of the residual plot titles and the legend.
#' @param show_original Show the curve fitted on all standards as a dashed
#'   line (see [plot_standard_curve()]).
#'
#' @return A cowplot grid.
#' @export
get_plots <- function(result, xtitle = '', ytitle = '', plot.theme = NULL, lang = 'en', show_original = TRUE) {
    standard_plot <- plot_standard_curve(result, xtitle = xtitle, ytitle = ytitle, show_original = show_original,
                                         lang = lang)
    fit_resid_plot <- plot_fitted_resid(result, xtitle = xtitle, lang = lang)

    if (!is.null(plot.theme)) {
        standard_plot <- standard_plot + plot.theme
        fit_resid_plot <- fit_resid_plot + plot.theme
    }

    cowplot::plot_grid(standard_plot, fit_resid_plot)
}

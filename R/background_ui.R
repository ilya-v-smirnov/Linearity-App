# Background correction for display: role labels and choices, background table and notes, wells table,
# background plots and comparison of background roles (with significance stars).
# Key: background_table(), background_text(), plot_background(), background_comparison(). Core logic: background.R.

#' Labels of Background Roles
#'
#' @param roles Roles (see [background_roles()]).
#' @param lang Language code.
#'
#' @return Character vector of translated labels.
#' @keywords internal
role_labels <- function(roles, lang = 'en') {
    vapply(roles, function(r) tr(paste0('data.type_', tolower(r)), lang), '', USE.NAMES = FALSE)
}


#' Choices of Background Roles
#'
#' The roles present on the plate, labelled with their number of wells.
#'
#' @param type Vector of well types.
#' @param lang Language code.
#'
#' @return A character vector of roles named by their labels.
#' @keywords internal
background_choices <- function(type, lang = 'en') {
    roles <- background_roles()
    n <- vapply(roles, function(r) sum(type %in% r), 0)
    roles <- roles[n > 0]
    if (length(roles) == 0) return(character(0))
    stats::setNames(roles, paste0(role_labels(roles, lang), ' (', n[n > 0], ')'))
}


#' Roles with Their Number of Wells as Text
#' @keywords internal
roles_text <- function(counts, lang) {
    wells <- vapply(unname(counts), function(n) tr('bg.n_wells', lang, n = n), '')
    paste0(role_labels(names(counts), lang), ' (', wells, ')', collapse = ', ')
}


#' Wells Excluded by the User as Text
#' @keywords internal
excluded_text <- function(bg) {
    w <- bg$wells[bg$wells$excluded & bg$wells$role %in% bg$roles, , drop = FALSE]
    paste0(w$key, ' (', w$reason, ')', collapse = ', ')
}


#' Background Correction as a Table
#'
#' @param bg The `background` element of [calculate()] (see
#'   [background_summary()]).
#' @param lang Language code.
#'
#' @return A data.frame with translated column names: the roles used, the
#'   wells used out of the wells of these roles (e.g. `3/4`), their mean OD,
#'   SD and the value subtracted.
#' @keywords internal
background_table <- function(bg, lang = 'en') {
    num <- function(x) if (is.na(x)) '\u2014' else sprintf('%.4f', x)
    source <- if (length(bg$roles) == 0) tr('bg.none', lang) else paste(role_labels(bg$roles, lang), collapse = ' + ')
    subtracted <- if (isTRUE(bg$empty)) '\u2014' else sprintf('%.4f', bg$value)
    out <- data.frame(source, paste0(bg$n, '/', bg$n_roles), num(bg$mean), num(bg$sd), subtracted)
    names(out) <- vapply(c('bg.source', 'bg.used', 'bg.mean', 'bg.sd', 'bg.subtracted'), tr, '', lang = lang)
    out
}


#' Notes Under the Background Table
#'
#' @inheritParams background_table
#'
#' @return Character vector: the roles of the plate left out (the wells
#'   excluded by the user are listed in the table of the wells).
#' @keywords internal
background_notes <- function(bg, lang = 'en') {
    if (length(bg$unused) > 0) tr('bg.unused', lang, roles = roles_text(bg$unused, lang))
}


#' Warning About the Background Wells and the Lowest Calibrator
#'
#' @inheritParams background_table
#'
#' @return A `lin_message` for the finding of [blank_scatter()]: the net
#'   signal of the lowest calibrator at or below the background, or the range
#'   of the background wells above that signal.
#' @keywords internal
background_scatter_message <- function(bg) {
    sc <- bg$scatter
    if (identical(sc$reason, 'signal_at_background')) {
        return(lin_message('note.blank_signal', signal = sprintf('%.4f', sc$signal), level = sc$level,
                           conc = signif(sc$conc, 3)))
    }
    lin_message('note.blank_range', range = sprintf('%.4f', sc$range), signal = sprintf('%.4f', sc$signal),
                level = sc$level, conc = signif(sc$conc, 3))
}


#' Background Correction in One Line
#'
#' For the parameters of the report.
#'
#' @inheritParams background_table
#'
#' @return A character string.
#' @keywords internal
background_text <- function(bg, lang = 'en') {
    if (isTRUE(bg$empty)) return(tr('bg.unavailable', lang))
    if (length(bg$roles) == 0) return(tr('bg.none_subtracted', lang))
    out <- tr('bg.report', lang, roles = paste(role_labels(bg$roles, lang), collapse = ' + '),
              n = paste0(bg$n, '/', bg$n_roles),
              mean = if (is.na(bg$mean)) '\u2014' else sprintf('%.4f', bg$mean),
              sd = if (is.na(bg$sd)) '\u2014' else sprintf('%.4f', bg$sd),
              value = sprintf('%.4f', bg$value))
    # Wells excluded from a role not subtracted do not change the calculation
    if (any(bg$wells$excluded & bg$wells$role %in% bg$roles)) {
        out <- paste0(out, '; ', tr('bg.report_excluded', lang, wells = excluded_text(bg)))
    }
    out
}


#' Background Wells of an Imported Plate
#'
#' Tells on import which wells are subtracted as background by default and
#' which background-like wells are not.
#'
#' @param data Imported data.
#' @param lang Language code.
#'
#' @return A shiny tag.
#' @keywords internal
background_import_ui <- function(data, lang = 'en') {
    role <- default_background(data$type)
    controls <- control_wells_text(data$type, lang)
    count <- function(roles) stats::setNames(vapply(roles, function(r) sum(data$type %in% r), 0), roles)
    unused <- count(setdiff(background_roles(), role))
    unused <- unused[unused > 0]
    if (length(role) == 0) {
        # Background wells subtracted only when chosen (chromogen blank, blank sample)
        if (length(unused) > 0) {
            return(shiny::div(class = 'alert alert-light background-import', shiny::icon('fill-drip'), ' ',
                              tr('bg.import_optional', lang, roles = roles_text(unused, lang)),
                              paste0(' ', tr('bg.import_hint', lang)),
                              if (!is.null(controls)) paste0(' ', controls)))
        }
        return(shiny::p(class = 'text-muted', shiny::icon('circle-info'), ' ', tr('bg.import_none', lang),
                        if (!is.null(controls)) paste0(' ', controls)))
    }
    legacy <- identical(role, 'NC')
    shiny::div(class = paste('alert', if (legacy) 'alert-warning' else 'alert-light', 'background-import'),
               shiny::icon('fill-drip'), ' ',
               tr('bg.import_used', lang, roles = roles_text(count(role), lang)),
               if (legacy) paste0(' ', tr('bg.import_legacy', lang)),
               if (length(unused) > 0) paste0(' ', tr('bg.unused', lang, roles = roles_text(unused, lang))),
               paste0(' ', tr('bg.import_hint', lang)),
               if (!is.null(controls)) paste0(' ', controls))
}


#' No-Capture Controls of a Plate
#'
#' The no-capture controls planned on the plate are recognised, neither
#' subtracted as background nor analysed yet: the text says so.
#'
#' @param type Vector of well types.
#' @param lang Language code.
#'
#' @return Character string, or `NULL` without no-capture controls.
#' @keywords internal
control_wells_text <- function(type, lang = 'en') {
    counts <- vapply(control_types(), function(r) sum(type %in% r), 0)
    counts <- counts[counts > 0]
    if (length(counts) == 0) return(NULL)
    tr('bg.controls_pending', lang, roles = roles_text(counts, lang))
}


#' Wells of the Background Roles for Display
#'
#' @inheritParams background_table
#'
#' @return A data.frame with translated column names: role, position, OD,
#'   deviation from the value subtracted (empty when nothing is subtracted)
#'   and the status of the well (used,
#'   excluded by the user with the reason, or of a role left out); by role in
#'   the order of [background_roles()], then in the order of the plate, so
#'   that an exclusion does not move a row. `NULL`
#'   without background wells.
#' @keywords internal
background_wells_table <- function(bg, lang = 'en') {
    w <- bg$wells
    if (is.null(w) || nrow(w) == 0) return(NULL)
    # By role, then in the order of the plate: an exclusion does not move a row
    w <- w[order(match(w$role, background_roles()), seq_len(nrow(w))), , drop = FALSE]
    num <- function(x, fmt) ifelse(is.na(x), '', sprintf(fmt, x))
    status <- ifelse(w$used, tr('bg.used_yes', lang),
                     ifelse(w$excluded, paste0(tr('bg.status_excluded', lang), ': ', w$reason), tr('bg.used_no', lang)))
    # Without a background value there is nothing to deviate from
    subtracted <- is.null(bg$status) || identical(bg$status, 'ok')
    deviation <- if (subtracted) w$OD - bg$value else rep(NA_real_, nrow(w))
    out <- data.frame(role_labels(w$role, lang), w$key, num(w$OD, '%.4f'), num(deviation, '%+.4f'), status)
    names(out) <- vapply(c('bg.role', 'bg.position', 'bg.od', 'bg.deviation', 'bg.status'), tr, '', lang = lang)
    out
}


#' Points of the Background Plot
#'
#' The wells of the background roles, then the standards as measured, each
#' group at its own position on the x axis: the roles in the order of
#' [background_roles()], then the standard levels from the lowest; the
#' points of a group are spread around its position.
#'
#' @inheritParams background_table
#' @param standards All standard wells of the plan as measured: a data.frame
#'   with `conc` and `OD` (`NA` where it is missing), or `NULL`.
#' @param shown Concentrations of the standard levels shown (as character,
#'   see `as.character()`), or `NULL` for all; the IDs of the levels (S1,
#'   S2, ...) are those of the whole plan (see [standard_level_map()]).
#'
#' @return A data.frame with `x`, `OD`, `group` (index of the group), `kind`
#'   (`"used"`, `"unused"`, `"excluded"` or `"standard"`), `key` and
#'   `role`, with the attributes `labels` (labels of the groups) and
#'   `n_roles` (number of background groups).
#' @keywords internal
background_points <- function(bg, standards = NULL, lang = 'en', shown = NULL) {
    w <- bg$wells
    w <- w[!is.na(w$OD), , drop = FALSE]
    roles <- intersect(background_roles(), w$role)
    kind <- ifelse(w$used, 'used', ifelse(w$excluded, 'excluded', 'unused'))
    pts <- data.frame(group = match(w$role, roles), OD = w$OD, kind = kind, key = w$key, role = w$role)
    labels <- sub(' ', '\n', role_labels(roles, lang))
    if (!is.null(standards)) {
        # The IDs of the levels come from the whole plan, before the wells without an OD or the hidden
        # levels are left out
        level_map <- standard_level_map(standards$conc)
        standards <- standards[!is.na(standards$OD) & !is.na(standards$conc), , drop = FALSE]
        if (!is.null(shown)) standards <- standards[as.character(standards$conc) %in% shown, , drop = FALSE]
        levels <- sort(unique(standards$conc))
        if (length(levels) > 0) {
            pts <- rbind(pts, data.frame(group = length(roles) + match(standards$conc, levels), OD = standards$OD,
                                         kind = 'standard', key = NA_character_, role = 'standard'))
            labels <- c(labels, paste0(standard_names(levels, level_map), '\n', signif(levels, 3)))
        }
    }
    # The points of a group side by side, centred on its position
    spread <- stats::ave(seq_len(nrow(pts)), pts$group, FUN = function(i) (seq_along(i) - (length(i) + 1) / 2) * 0.12)
    pts$x <- pts$group + spread
    attr(pts, 'labels') <- labels
    attr(pts, 'n_roles') <- length(roles)
    pts
}


#' Plot of the Background Wells
#'
#' The OD of every well of a background role next to the standards as
#' measured (from the lowest level), so that the scatter of the blanks can be
#' judged against the signal of the calibrators. Wells used are filled,
#' wells of a role left out open, wells excluded by the user red crosses; the
#' dashed line is the value subtracted. A click on a background well excludes
#' or restores it. Standard levels can be hidden (`shown`), e.g. strong ones
#' that compress the scale of the blanks; the OD axis follows the points
#' shown.
#'
#' @inheritParams background_points
#'
#' @return A ggplot2 object, or `NULL` without background wells.
#' @keywords internal
plot_background <- function(bg, standards = NULL, lang = 'en', shown = NULL) {
    if (is.null(bg$wells) || all(is.na(bg$wells$OD))) return(NULL)
    pts <- background_points(bg, standards, lang, shown)
    labels <- attr(pts, 'labels')
    n_roles <- attr(pts, 'n_roles')
    kinds <- c(used = tr('bg.legend_used', lang), unused = tr('bg.legend_unused', lang),
               excluded = tr('bg.legend_excluded', lang), standard = tr('bg.legend_standard', lang))
    shown <- intersect(names(kinds), pts$kind)
    plot <- ggplot2::ggplot(pts, ggplot2::aes(.data$x, .data$OD, shape = .data$kind, fill = .data$kind,
                                               colour = .data$kind)) +
        ggplot2::geom_point(size = 2.8, stroke = 1) +
        ggplot2::scale_shape_manual(values = c(used = 21, unused = 21, excluded = 4, standard = 21),
                                    labels = kinds[shown], breaks = shown, name = NULL) +
        ggplot2::scale_fill_manual(values = c(used = 'grey20', unused = 'white', excluded = 'red',
                                              standard = '#9fc5e8'),
                                   labels = kinds[shown], breaks = shown, name = NULL) +
        ggplot2::scale_colour_manual(values = c(used = 'grey20', unused = 'grey20', excluded = 'red',
                                                standard = '#3d85c6'),
                                     labels = kinds[shown], breaks = shown, name = NULL) +
        ggplot2::scale_x_continuous(breaks = seq_along(labels), labels = labels,
                                    limits = c(0.5, length(labels) + 0.5), expand = c(0, 0)) +
        ggplot2::labs(x = NULL, y = tr('bg.od_measured', lang)) +
        lin_theme() +
        ggplot2::theme(legend.position = 'bottom', axis.text.x = ggplot2::element_text(size = 11),
                       legend.text = ggplot2::element_text(size = 12),
                       panel.grid.minor.x = ggplot2::element_blank())
    if (n_roles < length(labels)) {
        plot <- plot + ggplot2::geom_vline(xintercept = n_roles + 0.5, colour = 'grey60')
    }
    if (identical(bg$status, 'ok')) {
        plot <- plot + ggplot2::geom_hline(yintercept = bg$value, linetype = 'dashed', colour = 'blue')
    }
    plot
}


#' Comparison of the Background Roles
#'
#' The wells of every background role on the plate, whether ticked or not,
#' compared by a one-way ANOVA with Tukey's HSD, so that the user can see
#' whether the roles differ before choosing the wells subtracted. Wells
#' without an OD and wells excluded by the user are left out of the test.
#' Only roles with at least two wells take part; with fewer than two such
#' roles, or without scatter within the roles, there is no test.
#'
#' @inheritParams background_table
#'
#' @return `NULL` with fewer than two background roles on the plate (the
#'   design does not plan a comparison); otherwise a list with `roles` (the
#'   roles of the plate, in the order of [background_roles()]), `points`
#'   (`role`, `key`, `OD`, `excluded`: the wells with an OD), `summary`
#'   (`role`, `n`, `mean`, `sd` of the wells in the test), `pairs` (`role1`,
#'   `role2`, `diff`, `p`, `stars`; all pairs of the roles tested, `NULL`
#'   without a test), `untested` (roles with fewer than two wells) and
#'   `status` (`"ok"`, `"too_few"`: fewer than two roles with two wells, or
#'   `"no_variance"`).
#' @keywords internal
background_comparison <- function(bg) {
    w <- bg$wells
    if (is.null(w)) return(NULL)
    roles <- intersect(background_roles(), w$role)
    if (length(roles) < 2) return(NULL)
    pts <- w[!is.na(w$OD), c('role', 'key', 'OD', 'excluded'), drop = FALSE]
    test <- pts[!pts$excluded, , drop = FALSE]
    n <- vapply(roles, function(r) sum(test$role == r), 0)
    stat <- function(f) {
        vapply(roles, function(r) {
            x <- test$OD[test$role == r]
            if (length(x) == 0) NA_real_ else f(x)
        }, 0)
    }
    summary <- data.frame(role = roles, n = n, mean = stat(mean),
                          sd = stat(function(x) if (length(x) >= 2) stats::sd(x) else NA_real_),
                          row.names = NULL)
    tested <- roles[n >= 2]
    out <- list(roles = roles, points = pts, summary = summary, pairs = NULL,
                untested = setdiff(roles, tested), status = 'too_few')
    if (length(tested) < 2) return(out)
    test <- test[test$role %in% tested, , drop = FALSE]
    test$role <- factor(test$role, levels = tested)
    fit <- stats::aov(OD ~ role, data = test)
    if (sum(stats::residuals(fit)^2) <= 0) {
        out$status <- 'no_variance'
        return(out)
    }
    hsd <- stats::TukeyHSD(fit, 'role')$role
    # The rows are named "role2-role1" (the roles have no hyphen)
    parts <- do.call(rbind, strsplit(rownames(hsd), '-', fixed = TRUE))
    p <- unname(hsd[, 'p adj'])
    out$pairs <- data.frame(role1 = parts[, 2], role2 = parts[, 1], diff = unname(hsd[, 'diff']), p = p,
                            stars = significance_stars(p))
    out$status <- 'ok'
    out
}


#' Stars of Significance
#'
#' @param p P-values.
#'
#' @return `"***"` (p < 0.001), `"**"` (p < 0.01), `"*"` (p < 0.05) or
#'   `""`.
#' @keywords internal
significance_stars <- function(p) {
    as.character(cut(p, c(-Inf, 0.001, 0.01, 0.05, Inf), labels = c('***', '**', '*', ''), right = FALSE))
}


#' Notes Under the Comparison of the Background Roles
#'
#' @param cmp See [background_comparison()].
#' @param lang Language code.
#'
#' @return Character vector: all differences not significant, no test, or
#'   the roles left out of the test.
#' @keywords internal
background_comparison_notes <- function(cmp, lang = 'en') {
    if (is.null(cmp)) return(character(0))
    out <- character(0)
    if (identical(cmp$status, 'ok') && !any(cmp$pairs$p < 0.05)) out <- tr('bg.compare_ns', lang)
    if (identical(cmp$status, 'too_few')) out <- tr('bg.compare_too_few', lang)
    if (identical(cmp$status, 'no_variance')) out <- tr('bg.compare_no_variance', lang)
    if (length(cmp$untested) > 0 && !identical(cmp$status, 'too_few')) {
        out <- c(out, tr('bg.compare_untested', lang, roles = paste(role_labels(cmp$untested, lang), collapse = ', ')))
    }
    out
}


#' Points of the Plot of the Comparison of the Background Roles
#'
#' The wells of each role spread around its position on the x axis, like a
#' jitter, but by a fixed sequence in the order of the plate: a click finds
#' the well it is on, and an exclusion does not move the other points.
#'
#' @param cmp See [background_comparison()].
#'
#' @return A data.frame with `role`, `key`, `OD`, `excluded`, `x` (the
#'   position: index of the role plus the spread) and `kind` (`"used"`:
#'   in the test, `"untested"`: of a role not compared, `"excluded"`: by the
#'   user).
#' @keywords internal
comparison_points <- function(cmp) {
    pts <- cmp$points
    # The fractional parts of multiples of the golden ratio: spread evenly, irregular to the eye
    spread <- stats::ave(seq_len(nrow(pts)), pts$role,
                         FUN = function(i) ((seq_along(i) * 0.618034) %% 1 - 0.5) * 0.3)
    pts$x <- match(pts$role, cmp$roles) + spread
    pts$kind <- ifelse(pts$excluded, 'excluded', ifelse(pts$role %in% cmp$untested, 'untested', 'used'))
    pts
}


#' Plot of the Comparison of the Background Roles
#'
#' Every well of every background role on the plate (spread as by a jitter,
#' see [comparison_points()]), the mean and SD of the wells in the test
#' (wells of roles not compared are open), and a bracket with stars over each
#' pair of roles that differ significantly (Tukey's HSD, see
#' [background_comparison()]). Wells excluded by the user are red crosses. A
#' click on a well excludes or restores it.
#'
#' @param cmp See [background_comparison()].
#' @param lang Language code.
#'
#' @return A ggplot2 object, or `NULL` without a comparison or without any OD.
#' @keywords internal
plot_background_comparison <- function(cmp, lang = 'en') {
    if (is.null(cmp) || nrow(cmp$points) == 0) return(NULL)
    roles <- cmp$roles
    # A discrete axis (ggsignif places its brackets on the groups of x); the points at their own
    # positions on it, so that a click finds the well
    pts <- comparison_points(cmp)
    # The mean and the SD of the roles compared only
    sm <- cmp$summary[cmp$summary$n >= 2, , drop = FALSE]
    sm$x <- factor(sm$role, levels = roles)
    labels <- sub(' ', '\n', role_labels(roles, lang))
    plot <- ggplot2::ggplot(pts, ggplot2::aes(factor(.data$role, levels = roles), .data$OD)) +
        ggplot2::geom_point(ggplot2::aes(x = .data$x, shape = .data$kind, colour = .data$kind), size = 2.6,
                            stroke = 1) +
        ggplot2::scale_shape_manual(values = c(used = 16, untested = 1, excluded = 4)) +
        ggplot2::scale_colour_manual(values = c(used = 'grey30', untested = 'grey30', excluded = 'red')) +
        ggplot2::scale_x_discrete(labels = stats::setNames(labels, roles), drop = FALSE) +
        ggplot2::labs(x = NULL, y = tr('bg.od_measured', lang)) +
        lin_theme() +
        # The kinds of wells (filled, open, red crosses) are told in the help of the plot
        ggplot2::theme(legend.position = 'none')
    if (nrow(sm) > 0) {
        # The mean as a bar, the SD as whiskers
        plot <- plot +
            ggplot2::geom_errorbar(data = sm, ggplot2::aes(x = .data$x, ymin = .data$mean, ymax = .data$mean),
                                   width = 0.4, linewidth = 0.8, colour = '#3d85c6', inherit.aes = FALSE)
        sd <- sm[!is.na(sm$sd), , drop = FALSE]
        if (nrow(sd) > 0) {
            plot <- plot +
                ggplot2::geom_errorbar(data = sd, ggplot2::aes(x = .data$x, ymin = .data$mean - .data$sd,
                                                               ymax = .data$mean + .data$sd),
                                       width = 0.15, colour = '#3d85c6', inherit.aes = FALSE)
        }
    }
    sig <- cmp$pairs[!is.na(cmp$pairs$p) & cmp$pairs$p < 0.05, , drop = FALSE]
    if (nrow(sig) > 0) {
        sig$xmin <- pmin(match(sig$role1, roles), match(sig$role2, roles))
        sig$xmax <- pmax(match(sig$role1, roles), match(sig$role2, roles))
        # Narrow brackets lowest, each one a step above the previous
        sig <- sig[order(sig$xmax - sig$xmin, sig$xmin), , drop = FALSE]
        top <- max(pts$OD, sm$mean + ifelse(is.na(sm$sd), 0, sm$sd))
        span <- diff(range(c(pts$OD, top)))
        step <- if (span > 0) 0.1 * span else 0.1 * abs(top) + 0.01
        sig$y <- top + step * seq_len(nrow(sig))
        # The p-values are those of Tukey's HSD: ggsignif draws the brackets given, it does not test
        plot <- plot +
            ggplot2::expand_limits(y = max(sig$y) + step * 0.6) +
            ggsignif::geom_signif(xmin = sig$xmin, xmax = sig$xmax, annotations = sig$stars, y_position = sig$y,
                                  tip_length = 0.02, textsize = 5, vjust = 0.4)
    }
    plot
}

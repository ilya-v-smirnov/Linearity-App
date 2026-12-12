# Standard curve step (Shiny module): model/weights/background settings, curve and residual plots,
# exclusion of standard points, model comparison, coefficients, verdict. Runs calculate() (calibration.R).
# Key: mod_curve_ui(), mod_curve_server() -> list of reactives used by all later steps (see @return).
# Helpers: export_lock.R, curve_display.R, background_ui.R, verdict.R, exclusions.R.

#' Standard Curve Module
#'
#' Model and weighting selection, acceptance criteria of the standards,
#' standard curve and residual plots, warnings, exclusion of standard points
#' (click on a point, a reason is required), comparison of models and the
#' model parameters with the verdict of the run and the quality of the
#' standards.
#'
#' @param id Module id.
#' @param lang Language code.
#' @param data Reactive with validated input data.
#' @param rounding Reactive from [mod_rounding_server()]: the rounding of the
#'   coefficients and of the effect of the exclusions shown (not of the
#'   calculation, which keeps full precision).
#' @param criteria Reactive with acceptance criteria (see [qc_criteria()]).
#' @param options Reactive from [mod_quant_options_server()]: handling of
#'   samples outside the quantification range.
#' @param analyte Reactive with the analyte given on the Data import step
#'   (see [mod_import]); `NULL`: not required for the exports.
#' @param analysis Reactive with the imported analysis (see [analysis_file]),
#'   `NULL` for none: its settings and exclusions are restored in
#'   place of the defaults of new data.
#'
#' @return `mod_curve_server()` returns a list of reactives: `result`
#'   (output of [calculate()]), `coef_table`, `notes` (translated warnings
#'   without those of the samples, see [sample_warning_keys()]),
#'   `plot_args` (axis titles), `units_ok`, `units` (the units of
#'   concentration, e.g. `"pg/ml"`; empty for none), `export_lock` (why the exports
#'   are locked, see [export_lock()]), `analyte` (`""` when not given), `model`, `weights`, `background` (settings),
#'   `exclusions` (user exclusions: `key`, `reason`), `background_exclusions`
#'   (background wells excluded by the user) and `comparison`
#'   (see [compare_models()]) and `effect_tables` (original and refitted
#'   calibration after exclusions, see [exclusion_effect_tables()]; `NULL`
#'   without exclusions) and `sheets` (the tables of the step, for the
#'   workbook of all tables, see [table_sheet()]) and `state` (the settings
#'   and the exclusions, for the analysis file, see [collect_analysis()]).
#' @name mod_curve
#' @keywords internal
NULL

#' @rdname mod_curve
mod_curve_ui <- function(id, lang) {
    ns <- shiny::NS(id)
    t <- function(key) tr(key, lang)
    models <- calibration_models()
    weights <- weighting_schemes()

    sidebar <- step_sidebar(
        sidebar_group(
            t('curve.group_axes'), 'pen',
            shiny::textInput(ns('xtitle'), t('curve.xtitle'), value = t('curve.xdefault'), width = '100%'),
            shiny::selectInput(ns('xunits'), t('curve.xunits'), choices = unit_choices(lang), selected = '',
                               width = '100%'),
            shiny::textInput(ns('ytitle'), t('curve.ytitle'), value = t('curve.ydefault'), width = '100%'),
            shiny::uiOutput(ns('save_plot_ui'))
        ),
        sidebar_group(
            t('curve.group_model'), 'chart-line',
            shiny::radioButtons(ns('model'), t('curve.model'),
                                choices = stats::setNames(models, vapply(paste0('model.', models), t, '')),
                                selected = 'LRM'),
            shiny::selectInput(ns('weights'), with_tooltip(t('curve.weights'), t('curve.weights_help')),
                               choices = stats::setNames(weights, weight_labels(weights, lang)),
                               selected = 'none'),
            # Models on the original OD scale only: on log10 scales a signal at the background has no inverse
            shiny::conditionalPanel(
                condition = "input.model != 'LRM' && input.model != 'QRM'", ns = ns,
                shiny::radioButtons(ns('at_blank'), with_tooltip(t('blank.rule'), t('blank.rule_help')),
                                    choices = stats::setNames(blank_rules(), blank_rule_labels(lang = lang)),
                                    selected = 'range', width = '100%')
            ),
            # Quadratic models only: the branch of the parabola used for quantification
            shiny::conditionalPanel(
                condition = "input.model == 'QUAD' || input.model == 'QRM'", ns = ns,
                shiny::checkboxInput(ns('use_interval'),
                                     with_tooltip(t('curve.interval_use'), t('curve.interval_help')),
                                     value = FALSE, width = '100%'),
                shiny::conditionalPanel(
                    condition = 'input.use_interval', ns = ns,
                    shiny::div(class = 'crit-row',
                               shiny::tags$label(`for` = ns('interval_from'), t('curve.interval_from')),
                               shiny::numericInput(ns('interval_from'), NULL, value = NA, min = 0)),
                    shiny::div(class = 'crit-row',
                               shiny::tags$label(`for` = ns('interval_to'), t('curve.interval_to')),
                               shiny::numericInput(ns('interval_to'), NULL, value = NA, min = 0))
                )
            )
        ),
        mod_criteria_view_ui('criteria', lang, 'standards')
    )

    main <- bslib::navset_card_underline(
        id = ns('tabs'),
        full_screen = TRUE,
        # The background comes first (it is subtracted before the curve is fitted); the curve opens
        selected = 'curve',
        bslib::nav_panel(
            t('bg.group'), value = 'background', icon = shiny::icon('fill-drip'),
            # The parts of the tab (choice of the mode, comparison of the roles, wells subtracted, plot, table
            # of the wells) are set apart by space
            shiny::div(class = 'step-view',
                       shiny::div(class = 'bg-part',
                                  shiny::h5(with_tooltip(t('bg.section'), t('bg.help'))),
                                  # No subtraction is an explicit choice; with subtraction, the roles are ticked
                                  # and single wells are excluded on the plot below
                                  shiny::radioButtons(ns('bg_mode'), NULL, inline = TRUE,
                                                      choices = stats::setNames(c('subtract', 'none'),
                                                                                c(t('bg.mode_subtract'),
                                                                                  t('bg.mode_none'))))),
                       # With two or more background roles on the plate: do they differ? Before the roles are ticked
                       shiny::conditionalPanel(
                           "output.bg_compare_shown == 'TRUE'", ns = ns,
                           shiny::div(class = 'bg-part',
                                      shiny::h6(class = 'bg-compare-title',
                                                with_tooltip(t('bg.compare_section'), t('bg.compare_help'))),
                                      shiny::div(class = 'background-panel',
                                                 shiny::plotOutput(ns('background_compare_plot'), height = '260px',
                                                                   click = ns('background_compare_click'))),
                                      shiny::uiOutput(ns('background_compare_notes')))
                       ),
                       shiny::div(class = 'bg-part',
                                  shiny::conditionalPanel(
                                      condition = "input.bg_mode != 'none'", ns = ns,
                                      shiny::checkboxGroupInput(ns('background'), t('bg.roles'),
                                                                choices = character(0), inline = TRUE)
                                  ),
                                  shiny::tableOutput(ns('background_table')),
                                  shiny::uiOutput(ns('background_warning')),
                                  shiny::uiOutput(ns('background_notes'))),
                       shiny::div(class = 'bg-part',
                                  shiny::h5(with_tooltip(t('bg.plot_section'), t('bg.click_hint'))),
                                  shiny::div(class = 'background-panel',
                                             shiny::plotOutput(ns('background_plot'), height = '300px',
                                                               click = ns('background_click'))),
                                  # Calibrators shown on the plot: hiding the strong ones rescales the OD axis
                                  # to the blanks
                                  shiny::div(class = 'level-toggles',
                                             shiny::checkboxGroupInput(ns('bg_levels'),
                                                                       with_tooltip(t('bg.levels_shown'),
                                                                                    t('bg.levels_help')),
                                                                       choices = character(0), inline = TRUE))),
                       shiny::div(class = 'bg-part',
                                  shiny::h5(with_tooltip(t('bg.wells_section'), t('bg.table_help'))),
                                  # A double click on a row excludes or restores the well
                                  shiny::div(class = 'dblclick-table', `data-input` = ns('background_dblclick'),
                                             shiny::tableOutput(ns('background_wells'))),
                                  # Under all the tables, while wells are excluded
                                  shiny::uiOutput(ns('background_restore'))))
        ),
        bslib::nav_panel(
            with_tooltip(t('curve.title'), t('curve.click_hint'), placement = 'bottom'), value = 'curve',
            shiny::div(
                class = 'step-view',
                # The background chosen is unavailable: the curve is shown on the OD as measured
                shiny::uiOutput(ns('background_alert')),
                # Each plot in a panel of limited width; the panels stay next to each other
                # on the left, the statistics of the curve in one row below them, then the
                # comparison of models
                shiny::div(
                    class = 'curve-panels',
                    shiny::div(class = 'curve-panel',
                               shiny::plotOutput(ns('curve'), height = 'auto', click = ns('curve_click'))),
                    shiny::div(class = 'curve-panel',
                               shiny::plotOutput(ns('resid'), height = 'auto', click = ns('resid_click')))
                ),
                shiny::uiOutput(ns('curve_stats')),
                shiny::h5(with_tooltip(t('curve.compare'), t('compare.note'))),
                shiny::uiOutput(ns('compare_mark')),
                # A click on a row chooses the model, as the buttons of the sidebar
                shiny::div(class = 'click-table', `data-input` = ns('compare_click'),
                           shiny::tableOutput(ns('compare'))),
                shiny::uiOutput(ns('compare_note')),
                shiny::uiOutput(ns('notes')),
                shiny::uiOutput(ns('exclusions'))
            )
        ),
        bslib::nav_panel(
            t('curve.coefs'), value = 'coefs',
            shiny::div(class = 'step-view',
                       shiny::uiOutput(ns('verdict')),
                       shiny::uiOutput(ns('refit_note')),
                       shiny::h5(t('curve.section_equation')),
                       shiny::uiOutput(ns('equation')),
                       shiny::h5(t('curve.section_coefs')),
                       shiny::tableOutput(ns('coefs')),
                       shiny::uiOutput(ns('coef_note')),
                       # The table and the plot of the bias share the width of the table
                       shiny::div(class = 'std-block',
                                  shiny::h5(with_tooltip(t('quality.section_standards'), t('quality.backcalc_legend'))),
                                  shiny::tableOutput(ns('standards')),
                                  # Where the curve over- or underestimates, along the concentration
                                  shiny::h5(with_tooltip(t('quality.section_bias'), t('quality.bias_help'))),
                                  shiny::div(class = 'bias-panel',
                                             shiny::plotOutput(ns('bias'), height = 'auto', click = ns('bias_click')))),
                       # Collapsed by default
                       shiny::tags$details(class = 'std-points',
                                           shiny::tags$summary(with_tooltip(t('quality.section_points'),
                                                                            t('quality.points_criteria'))),
                                           shiny::p(class = 'text-muted small', t('quality.points_hint')),
                                           # A double click on a row excludes or restores the point
                                           shiny::div(class = 'dblclick-table', `data-input` = ns('points_dblclick'),
                                                      shiny::tableOutput(ns('points')))),
                       # The wells against the plan: only when a level deviates from it, collapsed by default
                       shiny::uiOutput(ns('wells_block')),
                       shiny::h5(t('quality.section_curve')),
                       shiny::tableOutput(ns('curve_quality')))
        )
    )

    bslib::layout_sidebar(sidebar = sidebar, main)
}

#' Default Title of the X Axis
#'
#' The concentration of the analyte (`"IL-6 concentration"`,
#' `"Концентрация IL-6"`); without an analyte the concentration alone.
#'
#' @param analyte The analyte (`""` for none).
#' @param lang Language code.
#'
#' @return A string.
#' @keywords internal
x_axis_default <- function(analyte, lang = 'en') {
    if (length(analyte) != 1 || is.na(analyte) || !nzchar(trimws(analyte))) return(tr('curve.xdefault', lang))
    tr('curve.xdefault_analyte', lang, analyte = trimws(analyte))
}

#' @rdname mod_curve
mod_curve_server <- function(id, lang, data, rounding, criteria = shiny::reactive(qc_criteria()),
                             options = shiny::reactive(list()), analyte = NULL,
                             analysis = shiny::reactive(NULL)) {
    shiny::moduleServer(id, function(input, output, session) {
        ns <- session$ns
        t <- function(key, ...) tr(key, lang, ...)
        no_exclusions <- data.frame(key = character(0), reason = character(0))
        # Roles of the background wells: the default of the plate until the user changes them
        bg_roles <- shiny::reactiveVal(NULL)
        # Subtraction (`"subtract"`) or the explicit choice of none (`"none"`, the default without background wells)
        bg_mode <- shiny::reactiveVal('subtract')
        exclusions <- shiny::reactiveVal(no_exclusions)
        bg_exclusions <- shiny::reactiveVal(no_exclusions)
        # The point clicked last, on the curve (`standard`) or among the background wells (`background`)
        clicked <- shiny::reactiveVal(NULL)
        # Standard levels shown on the plot of the background wells (the view only, not the calculation)
        shown_levels <- shiny::reactiveVal(NULL)

        # New data: forget the exclusions; the units must be chosen again. The data of an imported analysis
        # come with its exclusions, background, units and curve
        shiny::observeEvent(data(), {
            saved <- analysis()
            exclusions(or(saved$curve$exclusions, no_exclusions))
            bg_exclusions(or(saved$background$exclusions, no_exclusions))
            roles <- or(saved$background$roles, default_background(data()$type))
            bg_roles(roles)
            bg_mode(or(saved$background$mode, if (length(roles) == 0) 'none' else 'subtract'))
            shiny::updateRadioButtons(session, 'bg_mode', selected = bg_mode())
            shiny::updateCheckboxGroupInput(session, 'background', choices = background_choices(data()$type, lang),
                                            selected = roles)
            shiny::updateSelectInput(session, 'xunits', selected = or(saved$curve$units, ''))
            # The monotonic interval starts from the range of the standards of the new data
            conc <- data()$conc[data()$type == 'standard']
            conc <- conc[!is.na(conc)]
            # All standard levels shown again on the plot of the background wells
            levels <- sort(unique(conc))
            shown_levels(as.character(levels))
            shiny::updateCheckboxGroupInput(session, 'bg_levels',
                                            choices = stats::setNames(as.character(levels),
                                                                      standard_names(levels, standard_level_map(conc))),
                                            selected = as.character(levels), inline = TRUE)
            if (length(conc) > 0) {
                shiny::updateCheckboxInput(session, 'use_interval', value = FALSE)
                shiny::updateNumericInput(session, 'interval_from', value = min(conc))
                shiny::updateNumericInput(session, 'interval_to', value = max(conc))
            }
            if (!is.null(saved)) restore_curve(saved)
        })
        restore_curve <- function(saved) {
            s <- saved$curve
            for (name in c('model', 'at_blank')) shiny::updateRadioButtons(session, name, selected = s[[name]])
            shiny::updateSelectInput(session, 'weights', selected = s$weights)
            shiny::updateCheckboxInput(session, 'use_interval', value = s$use_interval)
            for (name in c('interval_from', 'interval_to')) {
                if (!is.na(s[[name]])) shiny::updateNumericInput(session, name, value = s[[name]])
            }
            shiny::updateTextInput(session, 'xtitle', value = saved_xtitle(saved))
            shiny::updateTextInput(session, 'ytitle', value = or(s$ytitle, t('curve.ydefault')))
        }
        # The titles of the axes of an imported analysis end with it
        shiny::observeEvent(analysis(), {
            if (!is.null(analysis())) return()
            shiny::updateTextInput(session, 'xtitle', value = x_axis_default(analyte_text(), lang))
            shiny::updateTextInput(session, 'ytitle', value = t('curve.ydefault'))
        }, ignoreNULL = FALSE, ignoreInit = TRUE)
        # The default titles are not in the file: they are given in the language of the app
        saved_xtitle <- function(saved) or(saved$curve$xtitle, x_axis_default(saved$analyte, lang))
        # Unticking all roles subtracts nothing only with "No background subtraction": with
        # subtraction chosen the background is then unavailable
        shiny::observeEvent(input$background, {
            bg_roles(if (is.null(input$background)) character(0) else input$background)
        }, ignoreNULL = FALSE, ignoreInit = TRUE)
        shiny::observeEvent(input$bg_mode, bg_mode(input$bg_mode), ignoreInit = TRUE)
        # No level ticked: the background wells alone
        shiny::observeEvent(input$bg_levels, {
            shown_levels(if (is.null(input$bg_levels)) character(0) else input$bg_levels)
        }, ignoreNULL = FALSE, ignoreInit = TRUE)
        units_ok <- shiny::reactive(units_chosen(input$xunits))
        analyte_text <- shiny::reactive(if (is.null(analyte)) '' else clean_analyte(analyte()))
        # The default title of the X axis names the analyte; a title edited by the user is kept. All the
        # defaults given are remembered: the input may not yet show the last one while the analyte is typed
        x_defaults <- shiny::reactiveVal(t('curve.xdefault'))
        titled <- NULL
        shiny::observeEvent(analyte_text(), {
            new <- x_axis_default(analyte_text(), lang)
            current <- shiny::isolate(input$xtitle)
            saved <- analysis()
            if (!is.null(saved) && !identical(titled, saved$id) && identical(analyte_text(), saved$analyte)) {
                # The analyte of an imported analysis arrives: its title may not be in the input yet
                titled <<- saved$id
                shiny::updateTextInput(session, 'xtitle', value = saved_xtitle(saved))
            } else if (is.null(current) || current %in% x_defaults()) {
                shiny::updateTextInput(session, 'xtitle', value = new)
            }
            x_defaults(unique(c(x_defaults(), new)))
        })
        # The status of the background does not depend on the fit (see background_info below)
        lock <- shiny::reactive({
            bg <- tryCatch(background_info(), error = function(e) NULL)
            export_lock(units_ok(), bg$status, is.null(analyte) || nzchar(clean_analyte(analyte())))
        })
        output$save_plot_ui <- shiny::renderUI(export_button_ui(ns('save_plot'), t('curve.save_plot'), 'image',
                                                                is.null(lock())))
        observe_locked_export(input, 'save_plot', lang, lock)

        settings <- shiny::reactive({
            shiny::req(input$model)
            curve_settings(input, bg_mode(), bg_roles())
        })

        result <- shiny::reactive({
            d <- data()
            s <- settings()
            o <- options()
            with_validation(
                calculate(d, model = s$model, weights = s$weights, interval = s$interval, background = s$background,
                          subtract_background = s$subtract, at_blank = s$at_blank, exclude = exclusions(),
                          exclude_background = bg_exclusions(),
                          criteria = criteria(),
                          explore = isTRUE(o$explore),
                          extrapolate = if (is.null(o$extrapolate)) character(0) else o$extrapolate,
                          lod = o$lod,
                          substitution = if (is.null(o$substitution)) 'none' else o$substitution,
                          fixed_value = if (is.null(o$fixed_value)) 0 else o$fixed_value),
                'common.calc_error', lang)
        })

        plot_args <- shiny::reactive({
            list(xtitle = paste0(input$xtitle, input$xunits), ytitle = input$ytitle)
        })

        plots <- shiny::reactive({
            args <- plot_args()
            get_plots(result(), xtitle = args$xtitle, ytitle = args$ytitle, lang = lang)
        })

        # Warnings of the samples are shown in the result summary
        notes <- shiny::reactive({
            message_text(Filter(function(m) !m$key %in% sample_warning_keys(), result()$notes), lang)
        })
        quality <- shiny::reactive(quality_tables(result()$quality, lang))
        # Values failing the acceptance criteria are highlighted in the app
        quality_marked <- shiny::reactive(quality_tables(result()$quality, lang, highlight = TRUE))

        coef_table <- shiny::reactive({
            r <- rounding()
            get_coef_ci(result()$fit, round_fun = r$fun, round_par = r$par)
        })

        # Common set of calibration wells: the data, the background, the exclusions by the user and the
        # rule for a signal at the background, not the model, so that it is there even when the chosen
        # model cannot be fitted (the same as calibration_pool of calculate())
        pool <- shiny::reactive({
            bg <- background_info()
            at_blank <- if (is.null(input$at_blank)) 'range' else input$at_blank
            calibration_pool(data(), bg$value, exclusions(), at_blank)
        })
        # All models on the common set of wells: the choice of the model does not change it. Without the
        # background chosen the comparison of the OD as measured would point to a model fitted to wrong data
        comparison <- shiny::reactive({
            shiny::validate(shiny::need(!isTRUE(background_info()$empty), t('compare.no_background')))
            compare_models(pool(), weights = if (is.null(input$weights)) 'none' else input$weights)
        })

        # The decision on the calibration with each model: the chosen one is the result itself, the others
        # are calculated with the same data, background, exclusions and criteria (no monotonic interval)
        acceptance <- shiny::reactive({
            shiny::req(!isTRUE(background_info()$empty))
            d <- data()
            s <- settings()
            chosen <- tryCatch(result(), error = function(e) NULL)
            results <- lapply(calibration_models(), function(m) {
                if (identical(m, s$model)) return(chosen)
                tryCatch(calculate(d, model = m, weights = s$weights, background = s$background,
                                   subtract_background = s$subtract, at_blank = s$at_blank, exclude = exclusions(),
                                   exclude_background = bg_exclusions(), criteria = criteria()),
                         error = function(e) NULL)
            })
            model_acceptance(stats::setNames(results, calibration_models()))
        })

        # Original (all standards) and refitted (without the excluded points) calibrations
        effect_tables <- shiny::reactive({
            r <- rounding()
            exclusion_effect_tables(result()$exclusion_effect, lang, r$fun, r$par)
        })

        # The plots are nearly square; the width of their panels follows the height of the
        # window (see the CSS), so that the statistics and the comparison of models fit
        plot_height <- function(name) {
            function() {
                width <- session$clientData[[paste0('output_', ns(name), '_width')]]
                if (is.null(width) || width <= 0) return(290)
                # Wide panels (the sidebar folded) are lower than square, so that the statistics stay on the screen
                max(200, round(min(0.83 * width, 370 + 0.35 * max(0, width - 446))))
            }
        }
        output$curve <- shiny::renderPlot({
            args <- plot_args()
            plot_standard_curve(result(), xtitle = args$xtitle, ytitle = args$ytitle, lang = lang)
        }, height = plot_height('curve'))
        output$resid <- shiny::renderPlot({
            plot_fitted_resid(result(), xtitle = plot_args()$xtitle, lang = lang)
        }, height = plot_height('resid'))
        # Warnings shown by the statistics below the plots are left out of the warnings box
        output$notes <- shiny::renderUI({
            # The unavailable background has its own box above the plots
            hidden <- c('note.not_quantified', 'note.wide_interval', 'note.lack_of_fit', 'quality.reason_background',
                        sample_warning_keys())
            shown <- Filter(function(m) !m$key %in% hidden, result()$notes)
            notes_ui(message_text(shown, lang), lang)
        })
        output$curve_stats <- shiny::renderUI({
            r <- result()
            shiny::div(class = 'curve-stats',
                       r2_ui(r$quality$curve$r2, lang),
                       mean_error_ui(r$fit, lang),
                       lof_ui(r$lack_of_fit, lang))
        })
        output$coefs <- shiny::renderTable({
            tab <- coef_table()
            tab[-1] <- lapply(tab[-1], as.character)
            tab
        })
        # The c of a 5PL is not the EC50: the row C50 is explained under the table
        output$coef_note <- shiny::renderUI({
            if (!identical(result()$fit$model, '5PL')) return(NULL)
            shiny::p(class = 'text-muted small', t('curve.c50_note'))
        })
        # The background does not depend on the fit: it is shown even if the curve cannot be fitted
        background_info <- shiny::reactive({
            d <- data()
            shiny::req(d, !is.null(bg_roles()))
            d$.key <- well_keys(d)
            subtract <- !identical(bg_mode(), 'none')
            roles <- if (subtract) bg_roles() else character(0)
            with_validation(background_summary(d, roles, bg_exclusions(), subtract), 'common.calc_error', lang)
        })
        # The background chosen has no usable well: said in the Background and the curve sub-tabs
        unavailable_ui <- function() {
            shiny::div(class = 'alert alert-danger background-unavailable', shiny::icon('circle-xmark'), ' ',
                       shiny::strong(t('quality.background_unavailable')), shiny::br(),
                       t('quality.background_unavailable_hint'))
        }
        output$background_alert <- shiny::renderUI({
            bg <- tryCatch(background_info(), error = function(e) NULL)
            if (isTRUE(bg$empty)) unavailable_ui()
        })
        # The standards as measured, for the scale of the scatter of the blanks
        raw_standards <- shiny::reactive({
            d <- data()
            d[!is.na(d$type) & d$type == 'standard', c('conc', 'OD'), drop = FALSE]
        })
        output$background_table <- shiny::renderTable(background_table(background_info(), lang))
        output$background_wells <- shiny::renderTable(background_wells_table(background_info(), lang))
        output$background_plot <- shiny::renderPlot({
            p <- plot_background(background_info(), raw_standards(), lang, shown = shown_levels())
            shiny::req(p)
            p
        })
        # All the background roles of the plate compared, whatever is ticked
        background_compare <- shiny::reactive(background_comparison(background_info()))
        # Not on the page: read by the condition of the block, hence sent also while hidden
        output$bg_compare_shown <- shiny::renderText(!is.null(background_compare()))
        shiny::outputOptions(output, 'bg_compare_shown', suspendWhenHidden = FALSE)
        output$background_compare_plot <- shiny::renderPlot({
            p <- plot_background_comparison(background_compare(), lang)
            shiny::req(p)
            p
        })
        output$background_compare_notes <- shiny::renderUI({
            lines <- background_comparison_notes(background_compare(), lang)
            if (length(lines) == 0) return(NULL)
            shiny::tagList(lapply(lines, function(x) shiny::p(class = 'text-muted small', x)))
        })
        output$background_warning <- shiny::renderUI({
            bg <- background_info()
            if (isTRUE(bg$empty)) return(unavailable_ui())
            if (!isTRUE(bg$scatter$warn)) return(NULL)
            shiny::div(class = 'alert alert-warning', shiny::icon('triangle-exclamation'), ' ',
                       message_text(list(background_scatter_message(bg)), lang))
        })
        output$background_restore <- shiny::renderUI({
            if (nrow(bg_exclusions()) == 0) return(NULL)
            shiny::actionButton(ns('restore_background'), t('bg.restore_all'), icon = shiny::icon('undo'),
                                class = 'btn-sm mb-2')
        })
        shiny::observeEvent(input$restore_background, bg_exclusions(no_exclusions))
        output$background_notes <- shiny::renderUI({
            lines <- c(background_notes(background_info(), lang), control_wells_text(data()$type, lang))
            if (length(lines) == 0) return(NULL)
            shiny::tagList(lapply(lines, function(x) shiny::p(class = 'text-muted small', x)))
        })
        output$verdict <- shiny::renderUI(verdict_ui(result(), lang, unit = sub('^, ', '', input$xunits)))
        output$equation <- shiny::renderUI(model_equation_ui(result()$fit))
        output$standards <- shiny::renderTable(quality_marked()$standards, na = '',
                                               sanitize.text.function = function(x) x)
        output$points <- shiny::renderTable(standard_points_table(result(), lang, highlight = TRUE), na = '',
                                            sanitize.text.function = function(x) x)
        output$bias <- shiny::renderPlot({
            p <- plot_bias(result(), xtitle = plot_args()$xtitle, lang = lang)
            shiny::req(p)
            p
        }, height = plot_height('bias'))
        output$wells_block <- shiny::renderUI({
            if (is.null(quality_marked()$wells)) return(NULL)
            shiny::tags$details(class = 'std-points std-wells',
                                shiny::tags$summary(t('quality.section_wells')),
                                shiny::tableOutput(ns('wells')))
        })
        output$wells <- shiny::renderTable(quality_marked()$wells, na = '', sanitize.text.function = function(x) x)
        # Rendered while the details are collapsed, so that they open at once
        shiny::outputOptions(output, 'points', suspendWhenHidden = FALSE)
        shiny::outputOptions(output, 'wells', suspendWhenHidden = FALSE)
        output$curve_quality <- shiny::renderTable(quality()$curve, na = '')
        output$compare <- shiny::renderTable(comparison_table(comparison(), lang, acceptance()), na = '')
        # Without the background the table alone says why there is no comparison
        output$compare_note <- shiny::renderUI({
            shiny::req(!isTRUE(background_info()$empty))
            note <- comparison_note(comparison(), lang)
            if (is.null(note)) return(NULL)
            shiny::div(class = 'alert alert-warning compare-note', shiny::icon('triangle-exclamation'), ' ', note)
        })
        # The row of the chosen model is shaded (renderTable gives no classes to the rows)
        output$compare_mark <- shiny::renderUI({
            shiny::req(!isTRUE(background_info()$empty))
            row <- match(settings()$model, comparison()$model)
            if (is.na(row)) return(NULL)
            shiny::tags$style(sprintf('#%s tbody tr:nth-child(%d) td { background-color: var(--lin-tint); }',
                                      ns('compare'), row))
        })

        # A click on a row of the comparison chooses its model in the sidebar (which shades the row)
        shiny::observeEvent(input$compare_click, {
            model <- comparison()$model[input$compare_click$row]
            if (length(model) == 1 && !is.na(model) && model %in% calibration_models()) {
                shiny::updateRadioButtons(session, 'model', selected = model)
            }
        })

        # Exclusion of standard points --------------------------------------
        point_text <- function(p) {
            t('curve.point', well = p$key, conc = signif(p$conc, 3), od = signif(p$OD, 3))
        }

        # The same dialog excludes or restores a standard point or a background well
        store <- function(target) if (identical(target, 'background')) bg_exclusions else exclusions
        point_dialog <- function(text, reason = NULL, codes = exclusion_reasons(), section = 'curve',
                                 context = NULL) {
            if (!is.null(reason)) {
                return(shiny::showModal(shiny::modalDialog(
                    title = t(paste0(section, '.restore_title')),
                    shiny::p(text),
                    context,
                    shiny::p(t('exclusion.reason'), ': ', reason),
                    footer = shiny::tagList(shiny::modalButton(t('curve.cancel')),
                                            shiny::actionButton(ns('confirm_restore'), t('curve.restore')))
                )))
            }
            shiny::showModal(shiny::modalDialog(
                title = t(paste0(section, '.exclude_title')),
                shiny::p(text),
                context,
                shiny::radioButtons(ns('reason_choice'), t('curve.reason'),
                                    choices = stats::setNames(c(codes, 'other'),
                                                              c(exclusion_reasons(lang)[codes], t('reason.other'))),
                                    selected = character(0), width = '100%'),
                shiny::conditionalPanel(
                    condition = "input.reason_choice == 'other'", ns = ns,
                    shiny::textInput(ns('reason'), NULL, width = '100%',
                                     placeholder = t('reason.other_placeholder'))
                ),
                footer = shiny::tagList(shiny::modalButton(t('curve.cancel')),
                                        shiny::actionButton(ns('confirm_exclude'), t('curve.exclude')))
            ))
        }

        # Standard points of the fit and those excluded by the user: a click on the curve or a double
        # click on a row of the individual points opens the same dialog
        standard_points <- function(r) {
            rbind(
                data.frame(key = r$standard_data$.key, conc = r$standard_data$conc,
                           OD = r$standard_data$OD, excluded = rep(FALSE, nrow(r$standard_data))),
                data.frame(key = r$exclusions$key, conc = r$exclusions$conc,
                           OD = r$exclusions$OD, excluded = rep(TRUE, nrow(r$exclusions)))
            )
        }
        open_standard <- function(p) {
            if (is.null(p) || nrow(p) == 0) return()
            p <- p[1, ]
            clicked(list(key = p$key, target = 'standard'))
            # The well and its level against the criteria, and what an exclusion leaves to the level
            point_dialog(point_text(p), if (p$excluded) exclusions()$reason[exclusions()$key == p$key],
                         context = point_context_ui(result(), p$key, p$excluded, lang))
        }
        # Background wells of any role, subtracted or not: the comparison of the roles may call for an
        # exclusion before a role is ticked
        open_background <- function(w) {
            if (is.null(w) || nrow(w) == 0) return()
            w <- w[1, ]
            clicked(list(key = w$key, target = 'background'))
            text <- t('bg.point', well = w$key, role = role_labels(w$role, lang), od = signif(w$OD, 3))
            point_dialog(text, if (w$kind == 'excluded') bg_exclusions()$reason[bg_exclusions()$key == w$key],
                         codes = background_exclusion_reasons(), section = 'bg')
        }
        clickable_background <- function() background_points(background_info(), NULL, lang)

        shiny::observeEvent(input$curve_click, {
            open_standard(shiny::nearPoints(standard_points(result()), input$curve_click, xvar = 'conc',
                                            yvar = 'OD', threshold = 10, maxpoints = 1))
        })
        # The residuals and the bias of the wells: the well clicked, among those of the fit and those excluded
        click_standard <- function(points, click, yvar) {
            near <- shiny::nearPoints(points, click, xvar = 'conc', yvar = yvar, threshold = 10, maxpoints = 1)
            pts <- standard_points(result())
            open_standard(pts[pts$key %in% near$key, , drop = FALSE])
        }
        shiny::observeEvent(input$resid_click, click_standard(resid_points(result()), input$resid_click, 'y'))
        shiny::observeEvent(input$bias_click, click_standard(bias_points(result()), input$bias_click, 'bias'))
        shiny::observeEvent(input$points_dblclick, {
            pts <- standard_points(result())
            open_standard(pts[pts$key %in% input$points_dblclick$key, , drop = FALSE])
        })

        shiny::observeEvent(input$background_click, {
            open_background(shiny::nearPoints(clickable_background(), input$background_click, xvar = 'x',
                                              yvar = 'OD', threshold = 10, maxpoints = 1))
        })
        shiny::observeEvent(input$background_compare_click, {
            cmp <- background_compare()
            shiny::req(cmp)
            # The roles are a discrete axis, the wells are at numeric positions on it: without the levels
            # nearPoints takes x as the number it is
            click <- input$background_compare_click
            click$domain$discrete_limits <- NULL
            open_background(shiny::nearPoints(comparison_points(cmp), click, xvar = 'x', yvar = 'OD',
                                              threshold = 10, maxpoints = 1))
        })
        shiny::observeEvent(input$background_dblclick, {
            pts <- clickable_background()
            open_background(pts[pts$key %in% input$background_dblclick$key, , drop = FALSE])
        })

        # The dialog acts on the well it was opened for; that well is forgotten once it is done
        shiny::observeEvent(input$confirm_exclude, {
            shiny::req(clicked())
            choice <- if (is.null(input$reason_choice)) '' else input$reason_choice
            reason <- if (choice %in% exclusion_reasons()) {
                exclusion_reasons(lang)[[choice]]
            } else {
                trimws(if (is.null(input$reason)) '' else input$reason)
            }
            if (!nzchar(reason)) {
                shiny::showNotification(t('curve.reason_required'), type = 'warning')
                return()
            }
            target <- store(clicked()$target)
            ex <- target()
            target(rbind(ex[ex$key != clicked()$key, ],
                         data.frame(key = clicked()$key, reason = reason)))
            clicked(NULL)
            shiny::removeModal()
        })

        shiny::observeEvent(input$confirm_restore, {
            shiny::req(clicked())
            target <- store(clicked()$target)
            ex <- target()
            target(ex[ex$key != clicked()$key, , drop = FALSE])
            clicked(NULL)
            shiny::removeModal()
        })

        shiny::observeEvent(input$restore_all, exclusions(no_exclusions))

        output$exclusions <- shiny::renderUI({
            if (nrow(exclusions()) == 0) return(NULL)
            shiny::tagList(
                shiny::h4(t('curve.exclusions')),
                shiny::tableOutput(ns('exclusions_table')),
                shiny::p(class = 'text-muted small mt-2', shiny::icon('code-compare'), ' ', t('effect.hint')),
                shiny::actionButton(ns('restore_all'), t('curve.restore_all'), icon = shiny::icon('undo')),
                shiny::br(), shiny::br()
            )
        })

        # The comparison of the original and the refitted model has its own tab while points are excluded
        has_effect <- shiny::reactive({
            !is.null(tryCatch(result()$exclusion_effect, error = function(e) NULL))
        })
        refit_tab <- shiny::reactiveVal(FALSE)
        shiny::observeEvent(has_effect(), {
            if (has_effect() == refit_tab()) return()
            refit_tab(has_effect())
            toggle_refit_tab(session, has_effect(), lang)
        })
        # The exclusions of the calculation have the level names and the concentrations
        output$exclusions_table <- shiny::renderTable(exclusions_table(result()$exclusions, lang))
        output$effect <- shiny::renderUI({
            exclusion_effect_ui(effect_tables(), ns, result()$quality$criteria, lang)
        })
        output$effect_coefs <- shiny::renderTable(effect_tables()$coefs, na = '')
        output$effect_summary <- shiny::renderTable(effect_tables()$summary, na = '')
        output$effect_back_calc <- shiny::renderTable(effect_tables()$back_calc, na = '')
        output$refit_note <- shiny::renderUI({
            n <- nrow(result()$exclusions)
            if (n == 0) return(NULL)
            shiny::div(class = 'alert alert-info refit-note', shiny::icon('circle-info'), ' ',
                       t('curve.refit_note', n = n))
        })

        output$save_plot <- shiny::downloadHandler(
            filename = function() export_filename(Sys.Date(), analyte_text(), 'plot', 'jpeg'),
            content = function(file) {
                shiny::req(is.null(lock()))
                ggplot2::ggsave(file, plots(), width = 20, height = 10, units = 'cm', dpi = 600)
            }
        )

        # The tables of the step as shown, without the highlighting; a table that cannot be calculated is left out
        sheets <- shiny::reactive({
            safe <- function(x) tryCatch(x, error = function(e) NULL)
            sheet <- function(key, x) table_sheet(t(key), safe(x))
            bg <- safe(background_info())
            excluded <- safe(result()$exclusions)
            effect <- if (!is.null(excluded) && nrow(excluded) > 0) safe(effect_tables())
            list(sheet('bg.section', if (!is.null(bg)) background_table(bg, lang)),
                 sheet('bg.wells_section', if (!is.null(bg)) background_wells_table(bg, lang)),
                 sheet('curve.compare', comparison_table(comparison(), lang, safe(acceptance()))),
                 sheet('curve.exclusions', exclusions_table(result()$exclusions, lang)),
                 sheet('curve.section_coefs', coef_table()),
                 sheet('quality.section_standards', quality()$standards),
                 sheet('quality.section_points', standard_points_table(result(), lang)),
                 sheet('quality.section_wells', quality()$wells),
                 sheet('quality.section_curve', quality()$curve),
                 sheet('export.sheet_effect_coefs', effect$coefs),
                 sheet('effect.section_summary', effect$summary),
                 sheet('effect.section_back_calc', effect$back_calc))
        })

        # For the analysis file; the default titles are left out, so that they follow the language of the app
        state <- shiny::reactive({
            number <- function(x) if (is.numeric(x) && length(x) == 1) x else NA_real_
            title <- function(x, defaults) if (is.null(x) || x %in% defaults) NULL else x
            list(background = list(mode = bg_mode(), roles = bg_roles(), exclusions = bg_exclusions()),
                 curve = list(model = input$model, weights = or(input$weights, 'none'),
                              at_blank = or(input$at_blank, 'range'), use_interval = isTRUE(input$use_interval),
                              interval_from = number(input$interval_from), interval_to = number(input$interval_to),
                              xtitle = title(input$xtitle, x_defaults()), units = or(input$xunits, ''),
                              ytitle = title(input$ytitle, t('curve.ydefault')), exclusions = exclusions()))
        })

        list(result = result,
             state = state,
             sheets = sheets,
             coef_table = coef_table,
             notes = notes,
             plot_args = plot_args,
             units_ok = units_ok,
             units = shiny::reactive(sub('^, ', '', input$xunits)),
             export_lock = lock,
             analyte = analyte_text,
             model = shiny::reactive(settings()$model),
             weights = shiny::reactive(settings()$weights),
             background = shiny::reactive(settings()$background),
             background_exclusions = bg_exclusions,
             exclusions = exclusions,
             comparison = comparison,
             effect_tables = effect_tables)
    })
}

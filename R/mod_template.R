# Template step (Shiny module): plate layout parameters, editable plate map, template download.
# Also shared sidebar helpers: step_sidebar(), sidebar_group(), with_tooltip().

#' Template Step Module
#'
#' Step 1 of the analysis. The sidebar holds the parameters of the plate
#' layout and the download of the template (a plate maps workbook, see
#' [plate_maps_format], or a long table); the main area shows the
#' concentrations of the standard and the plate layout, which can be edited by
#' selecting wells and choosing their type (buttons grouped by kind: samples
#' and QC, blanks, no-capture controls), and under it what every type of well
#' is (see [well_types_ui()]).
#'
#' @param id Module id.
#' @param lang Language code.
#' @param analysis Reactive with the imported analysis (see [analysis_file]),
#'   `NULL` for none: its filling direction is restored.
#'
#' @return `mod_template_server()` returns a list of reactives: `layout` (the
#'   plate layout, a character matrix), `conc` (concentrations of the standard
#'   levels), `qc_conc` (nominal concentrations of the quality controls),
#'   `params` (all template parameters) and `by` (filling direction).
#' @name mod_template
#' @keywords internal
NULL

#' Sidebar of a Step
#'
#' The same width and padding on every step, wide enough for the labels of
#' the inputs (also those set in two columns) to stay on one line.
#'
#' @param ... Content of the sidebar.
#' @keywords internal
step_sidebar <- function(...) {
    bslib::sidebar(width = 390, padding = '1rem', class = 'step-sidebar', ...)
}

#' Group of Sidebar Inputs
#'
#' @param title,icon Title of the group and its icon.
#' @param ... Inputs of the group.
#' @param collapsible If `TRUE`, a click on the title folds the group (open
#'   at first); the title then shows a chevron.
#' @param badge Optional UI shown after the title, also when the group is
#'   folded (e.g. the state of its main switch).
#' @keywords internal
sidebar_group <- function(title, icon, ..., collapsible = FALSE, badge = NULL) {
    if (!collapsible) {
        return(shiny::div(class = 'sidebar-group',
                          shiny::div(class = 'sidebar-group-title', shiny::icon(icon), ' ', title, badge),
                          ...))
    }
    shiny::tags$details(class = 'sidebar-group sidebar-group-collapsible', open = NA,
                        shiny::tags$summary(class = 'sidebar-group-title', shiny::icon(icon), ' ', title, badge,
                                            shiny::icon('chevron-down', class = 'sidebar-group-chevron')),
                        shiny::div(class = 'sidebar-group-body', ...))
}

#' Text with a Tooltip and an Info Icon
#' @keywords internal
with_tooltip <- function(text, tip, placement = 'right') {
    bslib::tooltip(shiny::span(text, ' ', shiny::icon('circle-info', class = 'text-muted')),
                   tip, placement = placement)
}

#' @rdname mod_template
mod_template_ui <- function(id, lang) {
    ns <- shiny::NS(id)
    t <- function(key) tr(key, lang)
    choices <- function(values, keys) stats::setNames(values, vapply(keys, t, ''))

    sidebar <- step_sidebar(
        sidebar_group(
            t('template.plate'), 'table-cells',
            shiny::radioButtons(ns('size'), t('template.plate_size'), choices = c(96, 384),
                                selected = 96, inline = TRUE),
            shiny::radioButtons(ns('by'), t('template.by'),
                                choices = choices(c('column', 'row'), c('template.by_column', 'template.by_row')),
                                selected = 'column', inline = TRUE)
        ),
        sidebar_group(
            t('template.standards'), 'vial',
            shiny::fluidRow(
                shiny::column(6, shiny::numericInput(ns('start'), t('template.start'),
                                                     value = 100, min = 0, step = 10)),
                shiny::column(6, shiny::numericInput(ns('step'), t('template.step'),
                                                     value = 2, min = 1.1, step = 1))
            ),
            shiny::fluidRow(
                shiny::column(6, shiny::numericInput(ns('levels'), t('template.levels'),
                                                     value = 7, min = 3, step = 1)),
                shiny::column(6, shiny::numericInput(ns('replicates'), t('template.replicates'),
                                                     value = 2, min = 1, step = 1))
            ),
            # The well after each standard series
            shiny::radioButtons(ns('series_blank'), with_tooltip(t('template.series_blank'),
                                                                 t('template.series_blank_help')),
                                choices = choices(c('B', 'Z'), c('template.series_blank_b', 'template.series_blank_z')),
                                selected = 'B', inline = TRUE),
            shiny::radioButtons(ns('position'), t('template.position'),
                                choices = choices(c('before', 'after'),
                                                  c('template.position_before', 'template.position_after')),
                                selected = 'before', inline = TRUE)
        ),
        sidebar_group(
            t('template.samples_title'), 'flask',
            shiny::fluidRow(
                shiny::column(6, shiny::numericInput(ns('samples'), t('template.samples'),
                                                     value = 10, min = 0, step = 1)),
                shiny::column(6, shiny::numericInput(ns('sample_reps'), t('template.sample_reps'),
                                                     value = 2, min = 1, step = 1))
            ),
            shiny::radioButtons(ns('sample_dir'), t('template.sample_dir'),
                                choices = choices(c('horizontal', 'vertical'),
                                                  c('template.sample_dir_h', 'template.sample_dir_v')),
                                selected = 'horizontal', inline = TRUE)
        ),
        sidebar_group(
            with_tooltip(t('template.qc_title'), t('template.qc_help')), 'clipboard-check',
            shiny::numericInput(ns('qc_levels'), t('template.qc_levels'), value = 0, min = 0, max = 9, step = 1),
            shiny::uiOutput(ns('qc_inputs'))
        ),
        sidebar_group(
            t('template.export'), 'file-excel',
            shiny::radioButtons(ns('export'), NULL,
                                choiceNames = list(
                                    with_tooltip(t('template.export_maps'), t('template.export_help_maps')),
                                    with_tooltip(t('template.export_long'), t('template.export_help_long'))
                                ),
                                choiceValues = c('maps', 'long'),
                                selected = 'maps'),
            shiny::downloadButton(ns('download'), t('template.download'),
                                  icon = shiny::icon('download'), class = 'btn-primary w-100')
        )
    )

    button <- function(action, key, icon) {
        shiny::tags$button(type = 'button', class = paste0('btn btn-sm btn-well-', action),
                           `data-action` = action, disabled = NA, shiny::icon(icon), ' ', t(key))
    }
    # The buttons of the well types in rows, one row per group, its title on the left
    group <- function(key, ...) {
        shiny::div(class = 'plate-tool-group',
                   shiny::div(class = 'plate-tool-title', if (!is.null(key)) t(key)),
                   shiny::div(class = 'plate-tool-buttons', ...))
    }

    main <- bslib::card(
        full_screen = TRUE,
        bslib::card_header(t('template.preview')),
        bslib::card_body(
            shiny::div(
                class = 'step-view',
                shiny::h5(t('template.standards')),
                shiny::tableOutput(ns('standards')),
                shiny::h5(with_tooltip(t('template.layout'), t('template.edit_hint'), placement = 'bottom')),
                shiny::div(
                    class = 'plate-editor', `data-input` = ns('edit'),
                    shiny::div(
                        class = 'plate-toolbar',
                        group('template.group_samples',
                              shiny::uiOutput(ns('standard_tool'), inline = TRUE),
                              shiny::uiOutput(ns('sample_tool'), inline = TRUE),
                              shiny::uiOutput(ns('qc_tool'), inline = TRUE)),
                        group('template.group_blanks',
                              button('blank', 'template.edit_blank', 'square'),
                              button('chromogen_blank', 'template.edit_chromogen_blank', 'droplet'),
                              button('blank_sample', 'template.edit_blank_sample', 'vial'),
                              button('zero', 'template.edit_zero', 'circle')),
                        group('template.group_controls',
                              button('ncc_wash', 'template.edit_ncc_wash', 'ban'),
                              shiny::uiOutput(ns('ncc_sample_tool'), inline = TRUE),
                              shiny::uiOutput(ns('ncc_standard_tool'), inline = TRUE)),
                        group(NULL,
                              button('empty', 'template.edit_empty', 'eraser'),
                              shiny::span(class = 'plate-selection-count text-muted',
                                          `data-template` = t('template.selected'),
                                          tr('template.selected', lang, n = 0)),
                              shiny::actionButton(ns('reset'), t('template.edit_reset'),
                                                  icon = shiny::icon('rotate-left'),
                                                  class = 'btn-sm btn-outline-secondary ms-auto'))
                    ),
                    shiny::uiOutput(ns('plate')),
                    shiny::uiOutput(ns('shift'))
                ),
                shiny::uiOutput(ns('qc_preview')),
                # What every type of well is, always shown
                well_types_ui(lang)
            )
        )
    )

    bslib::layout_sidebar(sidebar = sidebar, main)
}

#' @rdname mod_template
mod_template_server <- function(id, lang, analysis = shiny::reactive(NULL)) {
    shiny::moduleServer(id, function(input, output, session) {
        # An imported analysis sets the filling direction (the order of the rows of its tables) only
        shiny::observeEvent(analysis(), {
            by <- analysis()$view$by
            if (!identical(by, input$by)) shiny::updateRadioButtons(session, 'by', selected = by)
        })

        notify_error <- function(e) {
            shiny::showNotification(condition_text(e, lang), type = 'error')
            shiny::req(FALSE)
        }
        params <- shiny::reactive({
            shiny::req(is.numeric(input$start), is.numeric(input$step), is.numeric(input$levels),
                       is.numeric(input$replicates), is.numeric(input$samples))
            reps <- input$sample_reps
            reps <- if (is.numeric(reps) && length(reps) == 1 && !is.na(reps) && reps >= 1) floor(reps) else 1
            list(size = as.numeric(or(input$size, 96)),
                 by = or(input$by, 'column'),
                 position = or(input$position, 'before'),
                 series_blank = or(input$series_blank, 'B'),
                 start = input$start, step = input$step, levels = input$levels,
                 replicates = input$replicates, samples = input$samples,
                 sample_reps = reps, sample_dir = or(input$sample_dir, 'horizontal'))
        })

        conc <- shiny::reactive({
            p <- params()
            with_validation(standard_series(p$start, p$step, p$levels), 'template.preview_error', lang)
        })

        # Plate layout: generated from the parameters, then edited by the user --
        generated <- shiny::reactive({
            p <- params()
            tryCatch(list(grid = plate_layout_codes(p$size, p$levels, p$replicates, p$samples,
                                                    by = p$by, standards = p$position,
                                                    series_blank = p$series_blank, sample_reps = p$sample_reps,
                                                    sample_dir = p$sample_dir),
                          error = NULL),
                     error = function(e) list(grid = NULL, error = e))
        })
        edited <- shiny::reactiveVal(NULL)
        # New structure of the layout discards the edits; the number of samples does not
        shiny::observeEvent(list(input$size, input$by, input$position, input$series_blank, input$levels,
                                 input$replicates, input$sample_reps, input$sample_dir),
                            edited(NULL), ignoreInit = TRUE)
        shiny::observeEvent(input$reset, edited(NULL))

        layout <- shiny::reactive({
            if (!is.null(edited())) return(edited())
            g <- generated()
            if (!is.null(g$error)) {
                shiny::validate(shiny::need(FALSE, tr('template.preview_error', lang,
                                                      message = condition_text(g$error, lang))))
            }
            g$grid
        })

        # The number of samples follows the edits ...
        set_layout <- function(grid) {
            edited(grid)
            n <- count_samples(grid)
            if (!identical(as.numeric(n), as.numeric(input$samples))) {
                shiny::updateNumericInput(session, 'samples', value = n)
            }
        }

        actions <- c('standard', 'blank', 'chromogen_blank', 'blank_sample', 'zero', 'ncc_wash', 'ncc_sample',
                     'ncc_standard', 'qc', 'sample', 'empty')
        shiny::observeEvent(input$edit, {
            e <- input$edit
            shiny::req(e$action %in% actions, length(e$wells) > 0)
            level <- suppressWarnings(as.integer(or(e$level, NA)))
            # The level of a QC, the sample or the calibrator level of a no-capture control, the level of
            # a standard (0: the levels in the order of filling), the replicates of a new sample
            p <- params()
            if (e$action == 'sample' && is.na(level)) level <- p$sample_reps
            limit <- switch(e$action, qc = qc_n(), ncc_standard = , standard = p$levels,
                            sample = length(layout()), NA)
            if (!is.na(limit)) shiny::req(!is.na(level), level >= if (e$action == 'standard') 0 else 1, level <= limit)
            if (e$action == 'ncc_sample') shiny::req(!is.na(level), paste0('X', level) %in% layout())
            set_layout(edit_layout(layout(), unlist(e$wells), e$action, n.levels = p$levels, by = p$by,
                                   qc_level = level, std_level = if (e$action == 'standard') level else 0,
                                   sample_reps = if (e$action == 'sample') level else p$sample_reps,
                                   sample_dir = p$sample_dir))
        })

        # The sample or the calibrator level of a no-capture control, chosen next to its button; the
        # choice is kept when the list is drawn again
        level_select <- function(id, action, label, options, values = sub('^[A-Z]+', '', options)) {
            selected <- shiny::isolate(input[[id]])
            shiny::tags$select(id = session$ns(id), class = 'form-select form-select-sm plate-level',
                               `data-level-for` = action, `aria-label` = label,
                               Map(function(o, v) {
                                   shiny::tags$option(value = v, o, selected = if (identical(v, selected)) NA)
                               }, options, values, USE.NAMES = FALSE))
        }
        sample_codes <- shiny::reactive({
            codes <- unique(layout()[!is.na(layout()) & grepl('^X[0-9]+$', layout())])
            codes[order(as.integer(sub('^X', '', codes)))]
        })
        output$ncc_sample_tool <- shiny::renderUI({
            codes <- sample_codes()
            if (length(codes) == 0) return(NULL)
            shiny::tagList(
                shiny::tags$button(type = 'button', class = 'btn btn-sm btn-well-ncc_sample',
                                   `data-action` = 'ncc_sample', disabled = NA, shiny::icon('flask'), ' ',
                                   tr('template.edit_ncc_sample', lang)),
                level_select('ncc_sample_level', 'ncc_sample', tr('data.type_ncc_sample', lang), codes)
            )
        })
        # The replicates of a new sample, from the selected well to the right or down; the choice
        # follows the replicates set on the left
        sample_reps <- shiny::reactive(params()$sample_reps)
        shown_reps <- NULL
        output$sample_tool <- shiny::renderUI({
            reps <- sample_reps()
            n <- seq_len(max(12, reps))
            # the choice is kept when the list is drawn again, until the replicates on the left change
            kept <- suppressWarnings(as.integer(shiny::isolate(input$sample_level)))
            selected <- if (identical(reps, shown_reps) && length(kept) == 1 && kept %in% n) kept else reps
            shown_reps <<- reps
            shiny::tagList(
                shiny::tags$button(type = 'button', class = 'btn btn-sm btn-well-sample', `data-action` = 'sample',
                                   disabled = NA, shiny::icon('flask'), ' ', tr('template.edit_sample', lang)),
                shiny::tags$select(id = session$ns('sample_level'), class = 'form-select form-select-sm plate-level',
                                   `data-level-for` = 'sample', `aria-label` = tr('template.sample_reps', lang),
                                   lapply(n, function(k) {
                                       shiny::tags$option(value = k, paste0('\u00d7', k),
                                                          selected = if (k == selected) NA)
                                   }))
            )
        })

        # A standard level, or the whole series in the order of filling
        output$standard_tool <- shiny::renderUI({
            n <- params()$levels
            shiny::tagList(
                shiny::tags$button(type = 'button', class = 'btn btn-sm btn-well-standard',
                                   `data-action` = 'standard', disabled = NA, shiny::icon('vials'), ' ',
                                   tr('template.edit_standard', lang)),
                level_select('standard_level', 'standard', tr('data.type_standard', lang),
                             c(paste0('S', seq_len(n)), tr('template.edit_standard_series', lang, n = n)),
                             c(as.character(seq_len(n)), '0'))
            )
        })
        output$ncc_standard_tool <- shiny::renderUI({
            shiny::tagList(
                shiny::tags$button(type = 'button', class = 'btn btn-sm btn-well-ncc_standard',
                                   `data-action` = 'ncc_standard', disabled = NA, shiny::icon('vial'), ' ',
                                   tr('template.edit_ncc_standard', lang)),
                level_select('ncc_standard_level', 'ncc_standard', tr('data.type_ncc_standard', lang),
                             paste0('S', seq_len(params()$levels)))
            )
        })

        # Quality controls: levels QC1...QCn with nominal concentrations -------
        qc_n <- shiny::reactive({
            n <- input$qc_levels
            if (!is.numeric(n) || length(n) != 1 || is.na(n)) 0L else as.integer(max(0, min(9, n)))
        })
        qc_conc <- shiny::reactive({
            vapply(seq_len(qc_n()), function(k) {
                v <- input[[paste0('qc_conc_', k)]]
                if (is.numeric(v) && length(v) == 1 && !is.na(v) && v > 0) v else NA_real_
            }, 0)
        })
        # Fewer levels remove the wells of the other levels
        shiny::observeEvent(qc_n(), {
            grid <- edited()
            if (!is.null(grid)) edited(trim_qc(grid, qc_n()))
        })

        output$qc_inputs <- shiny::renderUI({
            n <- qc_n()
            if (n == 0) return(NULL)
            inputs <- lapply(seq_len(n), function(k) {
                id <- session$ns(paste0('qc_conc_', k))
                shiny::div(
                    class = 'qc-conc',
                    shiny::tags$label(`for` = id, paste0('QC', k, ':')),
                    shiny::numericInput(id, NULL, value = shiny::isolate(input[[paste0('qc_conc_', k)]]), min = 0)
                )
            })
            shiny::tagList(shiny::tags$label(class = 'control-label', tr('template.qc_nominal', lang)), inputs)
        })

        output$qc_tool <- shiny::renderUI({
            n <- qc_n()
            if (n == 0) return(NULL)
            shiny::tagList(
                shiny::tags$button(type = 'button', class = 'btn btn-sm btn-well-qc', `data-action` = 'qc',
                                   disabled = NA, shiny::icon('clipboard-check'), ' ', tr('template.edit_qc', lang)),
                level_select('qc_level', 'qc', tr('template.qc_title', lang), paste0('QC', seq_len(n)))
            )
        })

        output$qc_preview <- shiny::renderUI({
            if (qc_n() == 0) return(NULL)
            shiny::tagList(shiny::h5(tr('template.qc_title', lang)), shiny::tableOutput(session$ns('qc_table')))
        })
        output$qc_table <- shiny::renderTable({
            values <- vapply(qc_conc(), function(x) if (is.na(x)) 'X' else format(signif(x, 4)), '')
            stats::setNames(as.data.frame(as.list(values)), paste0('QC', seq_along(values)))
        })

        # ... and the edited layout follows the number of samples
        shiny::observeEvent(input$samples, ignoreInit = TRUE, {
            grid <- edited()
            n <- input$samples
            if (is.null(grid) || !is.numeric(n) || is.na(n) || n < 0 || count_samples(grid) == n) return()
            p <- params()
            resized <- tryCatch(resize_samples(grid, n, by = p$by, sample_reps = p$sample_reps,
                                               sample_dir = p$sample_dir), error = function(e) {
                shiny::showNotification(condition_text(e, lang), type = 'error')
                NULL
            })
            if (is.null(resized)) {
                shiny::updateNumericInput(session, 'samples', value = count_samples(grid))
            } else {
                edited(resized)
            }
        })

        # Shift of the whole layout along the filling direction
        directions <- shiny::reactive(if (params()$by == 'column') c('left', 'right') else c('up', 'down'))

        output$shift <- shiny::renderUI({
            grid <- layout()
            icons <- c(left = 'arrow-left', right = 'arrow-right', up = 'arrow-up', down = 'arrow-down')
            buttons <- lapply(directions(), function(d) {
                b <- shiny::actionButton(session$ns(paste0('shift_', d)), tr(paste0('template.shift_', d), lang),
                                         icon = shiny::icon(icons[[d]]), class = 'btn-sm btn-outline-secondary')
                if (is.null(shift_layout(grid, d))) b <- shiny::tagAppendAttributes(b, disabled = NA)
                b
            })
            shiny::div(class = 'plate-shift', shiny::span(class = 'text-muted', tr('template.shift', lang)), buttons)
        })

        for (d in c('left', 'right', 'up', 'down')) {
            local({
                direction <- d
                shiny::observeEvent(input[[paste0('shift_', direction)]], {
                    shifted <- shift_layout(layout(), direction)
                    if (!is.null(shifted)) edited(shifted)
                })
            })
        }

        # Download ---------------------------------------------------------------
        export <- shiny::reactive(or(input$export, 'maps'))

        output$download <- shiny::downloadHandler(
            filename = function() {
                paste0(Sys.Date(), if (export() == 'maps') '_plate_maps.xlsx' else '_long_table.xlsx')
            },
            content = function(file) {
                tryCatch({
                    if (export() == 'maps') {
                        make_plate_maps(file, layout(), conc(), qc_conc = qc_conc())
                    } else {
                        write_long_table(make_long_table(layout(), conc(), by = params()$by, qc_conc = qc_conc()),
                                         file)
                    }
                }, error = notify_error)
            }
        )

        # Preview ---------------------------------------------------------------
        output$standards <- shiny::renderTable({
            values <- vapply(conc(), function(x) format(signif(x, 4)), '')
            stats::setNames(as.data.frame(as.list(values)), paste0('S', seq_along(values)))
        })

        output$plate <- shiny::renderUI(plate_map(layout(), lang = lang, editable = TRUE))

        list(layout = layout, conc = conc, qc_conc = qc_conc, params = params,
             by = shiny::reactive(or(input$by, 'column')))
    })
}

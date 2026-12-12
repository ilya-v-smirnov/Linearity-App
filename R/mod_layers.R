# Sub-tabs of the template step that fill the layers of the plate (Shiny modules): values placed on the wells
# (sample.name, sample.date, dilution, columns of the user) and the optical densities, passed to Data import.
# Key: new_layer(), mod_layer_ui()/mod_layer_server(), mod_od_ui()/mod_od_server(). Logic: plate_layers.R.

#' Layers of the Template (Modules)
#'
#' Each layer (see [plate_layers]) has a sub-tab with its own plate map. The
#' user types the values (a list, one per line, can be pasted), selects wells
#' and clicks a value, or places the whole list on the samples in the order of
#' filling. The values reach all the replicates of a sample unless this is
#' unticked. The same values can be typed, or pasted as a column of a
#' spreadsheet, in the list under the map (see [layer_rows()]), next to what the
#' other layers say of the sample. The sub-tab of the optical densities takes the grid pasted from
#' the plate reader and passes the filled plate to the Data import step.
#'
#' The buttons and the map are those of the plate editor (see
#' `inst/app/www/plate-editor.js`): they send `input$edit`, a list of `action`,
#' `wells` and `value`. The list (see `inst/app/www/layer-list.js`) sends the
#' action `fill` with `rows`, each with its `wells` and `text`; the values come
#' back to its fields in a message, so that it is not drawn again while the user
#' types.
#'
#' @param id Module id.
#' @param lang Language code.
#' @param name Name of the layer (the column of the data).
#' @param custom Whether the layer was added by the user and can be deleted.
#' @param layer Layer object, see `new_layer()`.
#' @param layout Reactive with the plate layout (character matrix of codes).
#' @param by Reactive with the filling direction.
#' @param others Reactive with the values of the other layers shown in the list:
#'   a named list of character matrices.
#' @param on_delete Function called when the user deletes the layer.
#' @param table Reactive with the data of the filled plate: a list of `data`,
#'   `problems` and `error` (`NULL` without errors).
#' @param on_transfer Function called with the data to pass on.
#'
#' @return `new_layer()`: a list of `name`, `custom`, and the [shiny::reactiveVal()]
#'   `values` (character matrix, `NULL` at first) and `palette` (the values typed
#'   by the user). The servers are called for their side effects on it.
#' @name mod_layers
#' @keywords internal
NULL

#' @rdname mod_layers
new_layer <- function(name, custom = FALSE) {
    list(name = name, custom = custom, values = shiny::reactiveVal(NULL), palette = shiny::reactiveVal(character(0)))
}

#' Pieces of the Toolbar of a Plate Editor
#'
#' `plate_tool_group()`: a row of the toolbar, its title on the left.
#' `plate_selection_count()`: the number of selected wells, kept by the browser.
#'
#' @param title Title of the row, or `NULL`.
#' @param ... Content of the row.
#' @param lang Language code.
#' @name plate_tools
#' @keywords internal
NULL

#' @rdname plate_tools
plate_tool_group <- function(title, ...) {
    shiny::div(class = 'plate-tool-group',
               shiny::div(class = 'plate-tool-title', title),
               shiny::div(class = 'plate-tool-buttons', ...))
}

#' @rdname plate_tools
plate_selection_count <- function(lang) {
    shiny::span(class = 'plate-selection-count text-muted', `data-template` = tr('template.selected', lang),
                tr('template.selected', lang, n = 0))
}

#' Button of a Plate Editor
#'
#' @param action Action sent to the server.
#' @param ... Content and attributes of the button.
#' @param any Whether the button works without a selection of wells.
#' @param class Additional classes.
#' @keywords internal
plate_tool_button <- function(action, ..., any = FALSE, class = 'btn-outline-secondary') {
    shiny::tags$button(type = 'button', class = paste('btn btn-sm', class), `data-action` = action,
                       `data-any` = if (any) NA, disabled = if (!any) NA, ...)
}

#' @rdname mod_layers
mod_layer_ui <- function(id, lang, name, custom = FALSE) {
    ns <- shiny::NS(id)
    t <- function(key, ...) tr(key, lang, ...)
    kind <- if (custom) 'custom' else sub('^sample[.]', '', name)
    field <- if (name == 'sample.date') {
        shiny::div(class = 'layer-date',
                   shiny::dateInput(ns('new'), NULL, format = 'dd.mm.yyyy', weekstart = 1, language = lang,
                                    width = '9rem'))
    } else {
        shiny::textAreaInput(ns('new'), NULL, rows = 2, width = '22rem', resize = 'vertical',
                             placeholder = t(paste0('layers.placeholder_', kind)))
    }
    shiny::div(
        class = 'step-view',
        shiny::p(class = 'text-muted layer-hint', t(paste0('layers.hint_', kind), name = name)),
        shiny::div(
            class = 'plate-editor layer-editor', `data-input` = ns('edit'),
            shiny::div(
                class = 'plate-toolbar',
                plate_tool_group(
                    t('layers.values'), field,
                    shiny::actionButton(ns('add'), t('layers.add'), icon = shiny::icon('plus'),
                                        class = 'btn-sm btn-outline-primary'),
                    if (custom) shiny::actionButton(ns('delete'), t('layers.delete'), icon = shiny::icon('trash'),
                                                    class = 'btn-sm btn-outline-secondary ms-auto')
                ),
                plate_tool_group(t('layers.assign'), shiny::uiOutput(ns('palette'), inline = TRUE)),
                plate_tool_group(
                    with_tooltip(t('layers.spread'), t('layers.spread_help'), placement = 'bottom'),
                    shiny::tags$input(id = ns('per'), type = 'number', class = 'form-control form-control-sm layer-per',
                                      value = 1, min = 1, step = 1, `aria-label` = t('layers.per')),
                    shiny::tags$label(`for` = ns('per'), class = 'text-muted', t('layers.per')),
                    plate_tool_button('spread', shiny::icon('arrow-down-1-9'), ' ', t('layers.spread_once'),
                                      any = TRUE),
                    plate_tool_button('cycle', shiny::icon('repeat'), ' ', t('layers.spread_cycle'), any = TRUE)
                ),
                plate_tool_group(
                    NULL,
                    plate_tool_button('erase', shiny::icon('eraser'), ' ', t('layers.erase')),
                    plate_selection_count(lang),
                    shiny::div(class = 'layer-replicates ms-auto',
                               shiny::checkboxInput(ns('replicates'), t('layers.replicates'), value = TRUE,
                                                    width = 'auto'))
                )
            ),
            shiny::uiOutput(ns('plate')),
            shiny::div(class = 'plate-tool-title layer-list-title',
                       with_tooltip(t('layers.list'), t('layers.list_help'), placement = 'top')),
            shiny::uiOutput(ns('list'), class = 'layer-list'),
            shiny::uiOutput(ns('split'))
        )
    )
}

#' List of the Values of a Layer, One Row per Sample or Well
#'
#' @param rows Data frame with `code`, `wells` (see [layer_rows()]), `text` and
#'   `refused`, whether the text is not a value of the layer.
#' @param context Data frame with the values of the other layers.
#' @param name Name of the layer.
#' @param lang Language code.
#'
#' @return A table with a text field in each row.
#' @keywords internal
layer_list_ui <- function(rows, context, name, lang) {
    title <- function(layer) {
        if (layer %in% sample_layers()) tr(paste0('layers.col_', sub('^sample[.]', '', layer)), lang) else layer
    }
    head <- c(tr('layers.col_code', lang), tr('layers.col_wells', lang), vapply(names(context), title, ''))
    shiny::tags$table(
        shiny::tags$thead(shiny::tags$tr(lapply(unname(head), shiny::tags$th),
                                         shiny::tags$th(class = 'layer-list-own', title(name)))),
        shiny::tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
            wells <- gsub(' ', ', ', rows$wells[i], fixed = TRUE)
            shiny::tags$tr(
                shiny::tags$th(rows$code[i]), shiny::tags$td(class = 'layer-list-wells', wells),
                lapply(unname(as.list(context)), function(x) shiny::tags$td(x[i])),
                shiny::tags$td(shiny::tags$input(
                    type = 'text', autocomplete = 'off', spellcheck = 'false', value = rows$text[i],
                    class = paste(c('form-control form-control-sm', if (rows$refused[i]) 'is-invalid'), collapse = ' '),
                    `data-wells` = rows$wells[i], `data-saved` = rows$text[i],
                    `aria-label` = paste0(title(name), ', ', rows$code[i], ' (', wells, ')')
                ))
            )
        }))
    )
}

#' @rdname mod_layers
mod_layer_server <- function(id, lang, layer, layout, by, others = function() list(), on_delete = NULL) {
    shiny::moduleServer(id, function(input, output, session) {
        t <- function(key, ...) tr(key, lang, ...)
        name <- layer$name
        warn <- function(text) shiny::showNotification(text, type = 'warning')
        grid <- shiny::reactive(layer_grid(layer$values(), layout(), name))

        # The values to choose from: those typed and those that came to the plate from the list
        palette <- shiny::reactive({
            g <- grid()
            unique(c(layer$palette(), stats::na.omit(g[fill_order(g, by())])))
        })
        refused <- shiny::reactiveVal(character(0))   # texts of the list that are not values, by the wells of the row
        warn_refused <- function(bad) {
            key <- switch(name, dilution = 'layers.bad_dilution', sample.date = 'layers.bad_date', 'layers.bad_value')
            warn(t(key, values = paste(unique(bad), collapse = ', ')))
        }

        put <- function(wells, values) {
            current <- fit_grid(layer$values(), layout())
            current[match(wells, well_grid(layout()))] <- values
            layer$values(current)
            if (length(refused()) == 0) return()
            over <- vapply(strsplit(names(refused()), ' ', fixed = TRUE), function(w) any(w %in% wells), logical(1))
            refused(refused()[!over])
        }

        shiny::observeEvent(input$add, {
            typed <- if (name == 'sample.date') {
                d <- input$new
                if (length(d) == 1 && !is.na(d)) format(as.Date(d), '%d.%m.%Y')
            } else {
                input$new
            }
            parsed <- parse_layer_values(typed, name)
            if (length(parsed$bad) > 0) {
                warn_refused(parsed$bad)
            } else if (length(parsed$values) == 0) {
                return(warn(t('layers.nothing_typed')))
            }
            layer$palette(unique(c(layer$palette(), parsed$values)))
            # What was refused stays in the field, to be corrected
            if (name != 'sample.date') {
                shiny::updateTextAreaInput(session, 'new', value = paste(parsed$bad, collapse = '\n'))
            }
        })

        # The list placed on the selected wells, or on all the wells open to the layer
        spread <- function(wells, cycle) {
            values <- palette()
            if (length(values) == 0) return(warn(t('layers.nothing_to_spread')))
            same <- !isFALSE(input$replicates)
            names <- well_grid(layout())
            if (length(wells) == 0) wells <- names[layer_required(layout(), name)]
            wells <- layer_targets(layout(), wells, name, same)
            if (length(wells) == 0) return(warn(t('layers.no_wells')))
            # In order: the values not on the plate yet, if there are any
            if (!cycle) {
                waiting <- setdiff(values, grid()[!names %in% wells])
                if (length(waiting) > 0) values <- waiting
            }
            per <- suppressWarnings(as.integer(or(input$per, 1)))
            placed <- spread_values(layout(), wells, values, if (length(per) == 1 && !is.na(per)) per else 1,
                                    cycle, by(), same)
            put(names(placed$values), placed$values)
            if (placed$empty > 0) warn(t('layers.spread_short', n = placed$empty))
            if (placed$unused > 0) warn(t('layers.spread_over', n = placed$unused))
        }

        # The fields of the list: one that was changed, or those that took a pasted column
        fill <- function(rows, over, columns) {
            open <- well_grid(layout())[layer_wells(layout(), name)]
            wells <- strsplit(vapply(rows, function(r) as.character(or(r$wells, '')), ''), ' ', fixed = TRUE)
            text <- trimws(vapply(rows, function(r) as.character(or(r$text, '')), ''))
            known <- vapply(wells, function(w) length(w) > 0 && all(w %in% open), logical(1))
            wells <- wells[known]
            text <- text[known]
            value <- clean_layer_values(text, name)
            put(unlist(wells), rep(value, lengths(wells)))
            # A refused text stays in its field, marked, and its wells are left without a value
            bad <- is.na(value) & nzchar(text)
            if (any(bad)) {
                refused(c(refused(), stats::setNames(text[bad], vapply(wells[bad], paste, '', collapse = ' '))))
                warn_refused(text[bad])
            }
            if (over > 0) warn(t('layers.fill_over', n = over))
            if (columns > 1) warn(t('layers.fill_columns'))
            answered(answered() + 1)
        }

        shiny::observeEvent(input$edit, {
            e <- input$edit
            shiny::req(e$action %in% c('assign', 'erase', 'drop', 'spread', 'cycle', 'fill'))
            if (e$action == 'fill') return(fill(e$rows, or(e$over, 0), or(e$columns, 1)))
            wells <- as.character(unlist(e$wells))
            value <- as.character(or(e$value, ''))
            if (e$action %in% c('spread', 'cycle')) return(spread(wells, e$action == 'cycle'))
            if (e$action == 'drop') {
                # A value taken off the list leaves the plate too
                shiny::req(value %in% palette())
                current <- fit_grid(layer$values(), layout())
                current[current %in% value] <- NA
                layer$values(current)
                return(layer$palette(setdiff(layer$palette(), value)))
            }
            targets <- layer_targets(layout(), wells, name, !isFALSE(input$replicates))
            if (length(targets) == 0) return(warn(t('layers.no_wells')))
            if (e$action == 'erase') return(put(targets, NA_character_))
            shiny::req(value %in% palette())
            put(targets, value)
        })

        if (!is.null(on_delete)) {
            shiny::observeEvent(input$delete, {
                shiny::showModal(shiny::modalDialog(
                    title = t('layers.delete_title', name = name), t('layers.delete_text'),
                    footer = shiny::tagList(shiny::modalButton(t('curve.cancel')),
                                            shiny::actionButton(session$ns('delete_ok'), t('layers.delete'),
                                                                class = 'btn-primary'))
                ))
            })
            shiny::observeEvent(input$delete_ok, {
                shiny::removeModal()
                on_delete()
            })
        }

        output$count <- shiny::renderUI(layer_count_ui(layer_count(layer$values(), layout(), name)))

        output$palette <- shiny::renderUI({
            values <- palette()
            if (length(values) == 0) return(shiny::span(class = 'text-muted', t('layers.no_values')))
            colours <- layer_colours(values, values, grid(), name)
            n <- vapply(values, function(v) sum(grid() %in% v), 0)
            shiny::div(class = 'layer-chips', lapply(seq_along(values), function(i) {
                shiny::span(
                    class = 'layer-chip', style = if (!is.na(colours[i])) paste0('background:', colours[i]),
                    plate_tool_button('assign', values[i], if (n[i] > 0) shiny::span(class = 'layer-chip-n', n[i]),
                                      `data-value` = values[i], class = 'layer-chip-value'),
                    plate_tool_button('drop', shiny::HTML('&times;'), `data-value` = values[i], any = TRUE,
                                      class = 'layer-chip-drop', title = t('layers.drop'),
                                      `aria-label` = paste(t('layers.drop'), values[i]))
                )
            }))
        })

        # Drawn again only when the map itself changes, not with the list of values: the selection is kept
        shown <- shiny::reactiveVal(NULL)
        shiny::observe({
            g <- tryCatch(grid(), error = function(e) NULL)
            shown(if (!is.null(g)) {
                colours <- g
                colours[] <- layer_colours(as.vector(g), palette(), g, name)
                list(codes = layout(), values = g, colours = colours, locked = !layer_wells(layout(), name))
            })
        })
        output$plate <- shiny::renderUI({
            layout()   # a layout that cannot be built says why
            s <- shown()
            shiny::req(s)
            plate_map(s$codes, s$values, lang = lang, editable = TRUE, colours = s$colours, locked = s$locked,
                      legend = list())
        })

        # The list: drawn again when its rows or the other layers change, not with the values
        rows <- shiny::reactive({
            x <- layer_rows(layer$values(), layout(), name, !isFALSE(input$replicates))
            x$refused <- x$wells %in% names(refused())
            x$text <- ifelse(x$refused, refused()[x$wells], ifelse(is.na(x$value), '', x$value))
            x
        })
        listed <- shiny::reactiveVal(NULL)
        shiny::observe({
            listed(tryCatch({
                x <- rows()[c('code', 'wells')]
                list(rows = x, context = layer_context(x, layout(), others()))
            }, error = function(e) NULL))
        })
        output$list <- shiny::renderUI({
            s <- listed()
            if (is.null(s) || nrow(s$rows) == 0) return(NULL)
            layer_list_ui(shiny::isolate(rows()), s$context, name, lang)
        })
        answered <- shiny::reactiveVal(0)   # the values are sent back also when none changed: "1:10" becomes 10
        shiny::observe({
            answered()
            x <- tryCatch(rows(), error = function(e) NULL)
            if (is.null(x)) return()
            session$sendCustomMessage('linapp-layer-list', list(
                id = session$ns('list'), wells = as.list(x$wells), text = as.list(unname(x$text)),
                refused = as.list(x$refused)
            ))
        })
        shiny::observeEvent(layout(), refused(character(0)), ignoreInit = TRUE)

        output$split <- shiny::renderUI({
            codes <- layer_split_samples(layer$values(), layout(), name)
            if (length(codes) == 0) return(NULL)
            shiny::div(class = 'alert alert-warning',
                       t('layers.split', codes = paste(codes, collapse = ', ')))
        })
    })
}


#' Filled and Open Wells of a Layer, for the Title of Its Tab
#' @keywords internal
layer_count_ui <- function(count) {
    done <- count[['all']] > 0 && count[['filled']] == count[['all']]
    shiny::span(class = paste('layer-count', if (done) 'layer-count-done'),
                paste0(count[['filled']], '/', count[['all']]))
}


#' Colours of the Values of a Layer
#'
#' One hue per value of the list; the dilutions on a sequential scale, the
#' darker the less diluted, as on the map of the imported plate (see
#' [plate_fill()]): those that are not on the plate have no colour.
#'
#' @param x Values to colour.
#' @param palette The list of values.
#' @param grid Values on the plate.
#' @param name Name of the layer.
#'
#' @return Character vector of colours, `NA` for none.
#' @keywords internal
layer_colours <- function(x, palette, grid, name) {
    if (name != 'dilution') return(grDevices::hcl(fill_hues(length(palette)), 35, 85)[match(x, palette)])
    levels <- unique(grid[!is.na(grid)])
    if (length(levels) == 0) return(rep(NA_character_, length(x)))
    fill_shade(250, fill_log_position(as.numeric(levels), high_is_dark = FALSE))[match(x, levels)]
}


#' @rdname mod_layers
mod_od_ui <- function(id, lang) {
    ns <- shiny::NS(id)
    t <- function(key) tr(key, lang)
    shiny::div(
        class = 'step-view',
        shiny::p(class = 'text-muted layer-hint', t('od.hint')),
        shiny::div(
            class = 'plate-editor layer-editor', `data-input` = ns('edit'),
            shiny::div(
                class = 'plate-toolbar',
                plate_tool_group(
                    with_tooltip(t('od.paste'), t('od.paste_help'), placement = 'bottom'),
                    shiny::textAreaInput(ns('text'), NULL, rows = 4, width = '34rem', resize = 'vertical',
                                         placeholder = t('od.placeholder')),
                    plate_tool_button('paste', shiny::icon('paste'), ' ', t('od.insert'), any = TRUE,
                                      class = 'btn-outline-primary')
                ),
                plate_tool_group(
                    NULL,
                    plate_tool_button('erase', shiny::icon('eraser'), ' ', t('layers.erase')),
                    plate_selection_count(lang),
                    shiny::actionButton(ns('transfer'), t('od.transfer'), icon = shiny::icon('arrow-right'),
                                        class = 'btn-sm btn-primary ms-auto')
                )
            ),
            shiny::uiOutput(ns('status')),
            shiny::uiOutput(ns('plate')),
            shiny::uiOutput(ns('problems'))
        )
    )
}

#' @rdname mod_layers
mod_od_server <- function(id, lang, layer, layout, table, on_transfer) {
    shiny::moduleServer(id, function(input, output, session) {
        t <- function(key, ...) tr(key, lang, ...)
        grid <- shiny::reactive(layer_grid(layer$values(), layout(), 'OD'))
        count <- shiny::reactive(layer_count(layer$values(), layout(), 'OD'))

        shiny::observeEvent(input$edit, {
            e <- input$edit
            shiny::req(e$action %in% c('paste', 'erase'))
            wells <- as.character(unlist(e$wells))
            names <- well_grid(layout())
            current <- fit_grid(layer$values(), layout())
            if (e$action == 'erase') {
                current[names %in% wells] <- NA
                return(layer$values(current))
            }
            # The first number goes to the upper left corner of the selection
            at <- which(matrix(names %in% wells, nrow(names)), arr.ind = TRUE)
            start <- if (nrow(at) > 0) names[min(at[, 1]), min(at[, 2])] else 'A1'
            pasted <- tryCatch(parse_od(input$text, layout(), start), error = function(e) {
                shiny::showNotification(condition_text(e, lang), type = 'error')
                NULL
            })
            if (is.null(pasted)) return()
            current[match(names(pasted$values), names)] <- pasted$values
            layer$values(current)
            shiny::updateTextAreaInput(session, 'text', value = '')
            if (length(pasted$bad) > 0) {
                shown <- utils::head(paste0(names(pasted$bad), ': ', pasted$bad), 10)
                shiny::showNotification(t('od.not_numbers', n = length(pasted$bad),
                                          values = paste(shown, collapse = ', ')), type = 'warning', duration = 10)
            }
        })

        # The data passed on, to say when the template changed afterwards
        sent <- shiny::reactiveVal(NULL)
        shiny::observeEvent(input$transfer, {
            if (count()[['filled']] == 0) return(shiny::showNotification(t('od.none'), type = 'error'))
            x <- table()
            if (!is.null(x$error)) {
                return(shiny::showNotification(t('od.not_ready', message = condition_text(x$error, lang)),
                                               type = 'error'))
            }
            sent(list(data = x$data, time = format(Sys.time(), '%H:%M')))
            on_transfer(x$data)
        })

        output$count <- shiny::renderUI(layer_count_ui(count()))
        output$status <- shiny::renderUI({
            s <- sent()
            if (is.null(s)) return(NULL)
            changed <- !identical(table()$data, s$data)
            shiny::div(class = paste('alert', if (changed) 'alert-warning' else 'alert-success'),
                       t(if (changed) 'od.changed' else 'od.sent', time = s$time))
        })
        output$plate <- shiny::renderUI({
            g <- grid()
            od <- as.numeric(g)
            top <- max(c(od, 0), na.rm = TRUE)
            colours <- text <- g
            colours[] <- fill_od_colour(if (top > 0) pmin(pmax(od / top, 0), 1) else od * 0)
            text[] <- fill_signif(od)
            # The empty wells are open too: the corner of a pasted block may be one
            plate_map(layout(), text, lang = lang, editable = TRUE, colours = colours, legend = list())
        })
        output$problems <- shiny::renderUI({
            if (count()[['filled']] == 0) return(NULL)
            found <- problems_table(table()$problems, lang)
            if (is.null(found)) return(NULL)
            shiny::div(class = 'alert alert-warning', shiny::strong(t('od.problems')),
                       shiny::tableOutput(session$ns('problems_table')))
        })
        output$problems_table <- shiny::renderTable(problems_table(table()$problems, lang))
    })
}

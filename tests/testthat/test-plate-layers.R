# Layers of the template: values given to the wells in the app (plate_layers.R, mod_layers.R)

layer_layout <- function() {
    layout <- LinearityApp:::plate_layout_codes(96, 7, 2, 4, sample_reps = 2)   # X1...X4 in columns 3 and 4
    layout <- LinearityApp:::edit_layout(layout, 'A6', 'ncc_sample', qc_level = 2)
    LinearityApp:::edit_layout(layout, c('B6', 'C6'), 'qc', qc_level = 1)
}

# A layer with the list of values placed on the plate
filled_layer <- function(layout, name, values, per = 1, cycle = TRUE) {
    wells <- LinearityApp:::well_grid(layout)
    placed <- LinearityApp:::spread_values(layout, wells[LinearityApp:::layer_wells(layout, name)], values, per, cycle)
    out <- LinearityApp:::fit_grid(NULL, layout)
    out[match(names(placed$values), wells)] <- placed$values
    out
}

test_that('a layer is open to its wells and a no-capture control follows its sample', {
    layout <- layer_layout()
    wells <- LinearityApp:::well_grid(layout)
    open <- function(name) wells[LinearityApp:::layer_wells(layout, name)]
    samples <- c(paste0(LETTERS[1:4], 3), paste0(LETTERS[1:4], 4))
    expect_setequal(open('sample.name'), samples)
    expect_setequal(open('dilution'), c(samples, 'B6', 'C6'))
    expect_length(open('Lot'), sum(!is.na(layout)))
    values <- filled_layer(layout, 'sample.name', c('a', 'b', 'c', 'd'))
    values['A', 1] <- 'hidden'   # kept in the well of a standard, not used
    grid <- LinearityApp:::layer_grid(values, layout, 'sample.name')
    expect_equal(grid[['A', 6]], 'b')
    expect_true(is.na(grid[['A', 1]]))
    # the QC are not counted among the dilutions to fill in
    expect_equal(LinearityApp:::layer_count(values, layout, 'dilution'), c(filled = 8, all = 8))
})

test_that('typed values are checked', {
    parse <- LinearityApp:::parse_layer_values
    expect_equal(parse('A 1\r\n\n B\tC\nB', 'sample.name')$values, c('A 1', 'B', 'C'))
    expect_equal(parse('a\nx', 'sample.name'), list(values = 'a', bad = 'x'))
    expect_equal(parse('1; 2,5 1:10 1/20 0 -2 abc 10', 'dilution'),
                 list(values = c('1', '2.5', '10', '20'), bad = c('0', '-2', 'abc')))
    expect_length(parse(NULL, 'sample.name')$values, 0)

    clean <- LinearityApp:::clean_layer_values
    expect_equal(clean(c('1:10', '', ' 2,5 ', 'abc', 'X'), 'dilution'), c('10', NA, '2.5', NA, NA))
    expect_equal(clean(c('3.12.2026', '03.12.26', '2026-12-03', '46359', '3/12/2026', 'visit 1', ' '), 'sample.date'),
                 c(rep('03.12.2026', 4), '3/12/2026', 'visit 1', NA))
    expect_equal(clean(c('31.02.2026', '2026-13-01', '2026', 'x'), 'sample.date'), rep(NA_character_, 4))
    expect_equal(clean(c(' 001', 'x'), 'sample.name'), c('001', NA))

    check <- LinearityApp:::check_layer_name
    expect_equal(check('  Coating  lot '), 'Coating lot')
    for (name in c('', 'a:b', 'a[1', 'a/b', strrep('a', 32))) expect_error(check(name), class = 'lin_error')
    for (name in c('OD', 'Conc', 'sample.Name', 'type', 'mean', 'flag')) expect_error(check(name), 'used by the app')
    expect_error(check('lot', 'Lot'), 'already a layer')
})

test_that('a list is placed on the samples with their replicates', {
    layout <- LinearityApp:::plate_layout_codes(96, 7, 2, 6, sample_reps = 2)
    wells <- LinearityApp:::well_grid(layout)[LinearityApp:::layer_wells(layout, 'sample.name')]
    spread <- LinearityApp:::spread_values
    # three samples at two dilutions
    names <- spread(layout, wells, c('a', 'b', 'c'), per = 2)
    expect_equal(unname(names$values[c('A3', 'A4', 'B3', 'C3', 'F4')]), c('a', 'a', 'a', 'b', 'c'))
    expect_equal(c(names$empty, names$unused), c(0, 0))
    dilutions <- spread(layout, wells, c('1', '10'), cycle = TRUE)
    expect_equal(unname(dilutions$values[paste0(LETTERS[1:6], 3)]), rep(c('1', '10'), 3))
    # shorter and longer lists
    expect_equal(spread(layout, wells, c('a', 'b'))$empty, 4)
    expect_equal(spread(layout, wells, letters[1:9])$unused, 3)
    # well by well
    each <- spread(layout, c('A3', 'A4'), c('1', '2'), replicates = FALSE, by = 'row')
    expect_equal(each$values, c(A3 = '1', A4 = '2'))

    expect_setequal(LinearityApp:::layer_targets(layout, c('A3', 'A1'), 'sample.name'), c('A3', 'A4'))
    expect_equal(LinearityApp:::layer_targets(layout, 'A3', 'sample.name', FALSE), 'A3')
    values <- LinearityApp:::fit_grid(NULL, layout)
    values['A', 3:4] <- c('p', 'q')
    values['B', 3] <- 'p'
    values['C', 3:4] <- 'p'
    expect_equal(LinearityApp:::layer_split_samples(values, layout, 'Prep'), c('X1', 'X2'))
})

test_that('the list has a row per sample, or per well where the replicates differ', {
    layout <- LinearityApp:::plate_layout_codes(96, 7, 2, 11, sample_reps = 2)
    layout <- LinearityApp:::edit_layout(layout, 'A9', 'ncc_sample', qc_level = 2)
    layout <- LinearityApp:::edit_layout(layout, c('B9', 'C9'), 'qc', qc_level = 1)
    rows <- LinearityApp:::layer_rows
    values <- filled_layer(layout, 'sample.name', letters[1:10])
    values['B', 4] <- 'other'
    x <- rows(values, layout, 'sample.name')
    expect_equal(x$code, c('X1', 'X2', 'X2', paste0('X', 3:11)))   # by number, the control follows its sample
    expect_equal(x$wells[1:3], c('A3 A4', 'B3', 'B4'))
    expect_equal(x$value[c(1:3, 12)], c('a', 'b', 'other', 'a'))
    expect_equal(nrow(rows(values, layout, 'sample.name', replicates = FALSE)), 22)
    expect_equal(tail(rows(NULL, layout, 'dilution')$code, 2), c('X11', 'QC1'))
    all <- rows(NULL, layout, 'Lot')
    expect_equal(all$code, c(paste0('X', 1:11), 'QC1', paste0('S', 1:7), 'B', 'NCC-X2'))
    expect_equal(unlist(strsplit(all$wells, ' ')) |> sort(), sort(LinearityApp:::well_grid(layout)[!is.na(layout)]))
    expect_equal(nrow(rows(NULL, LinearityApp:::fit_grid(NULL, layout), 'Lot')), 0)

    # what the other layers say of the wells of a row
    grid <- LinearityApp:::layer_grid(values, layout, 'sample.name')
    grid['C', 4] <- NA
    context <- LinearityApp:::layer_context(all, layout, list('My lot' = grid))
    expect_named(context, 'My lot')
    expect_equal(context[[1]][c(1:3, 12, 21)], c('a', 'b / other', 'c / \u2013', '', 'b'))
    expect_equal(dim(LinearityApp:::layer_context(all, layout, list())), c(0, 0))
    all$text <- ''
    all$refused <- all$code == 'X2'
    html <- as.character(LinearityApp:::layer_list_ui(all, context, 'Lot', 'en'))
    expect_match(html, 'is-invalid" data-wells="B3 B4"', fixed = TRUE)
    expect_match(html, '<td>b / other</td>', fixed = TRUE)
})

test_that('the values follow the codes when the layout is built again', {
    before <- LinearityApp:::plate_layout_codes(96, 7, 2, 4, sample_reps = 2)
    values <- filled_layer(before, 'sample.name', c('a', 'b', 'c', 'd'))
    one <- LinearityApp:::plate_layout_codes(96, 7, 2, 1, sample_reps = 2, sample_dir = 'vertical')
    carried <- LinearityApp:::carry_values(values, before, one)
    expect_equal(unname(carried$values[1:3, 3]), c('a', 'a', NA))
    # the samples that were not on the layout come back with it
    after <- LinearityApp:::plate_layout_codes(384, 7, 3, 4, sample_reps = 2)
    back <- LinearityApp:::carry_values(carried$values, one, after, carried$memory)$values
    expect_equal(unname(back[after %in% 'X4']), c('d', 'd'))
    expect_equal(dim(back), c(16, 24))
})

test_that('optical densities are read from pasted text', {
    layout <- LinearityApp:::plate_layout_codes(96, 7, 2, 4)
    read <- function(text, start = 'A1') LinearityApp:::parse_od(text, layout, start)
    # a labelled grid anywhere in the text, with a decimal comma
    text <- paste(c('Absorbance 450', paste(c('', 1:12), collapse = '\t'),
                    vapply(1:8, function(r) paste(c(LETTERS[r], rep(paste0('0,', r), 11), 'OVRFLW'),
                                                  collapse = '\t'), '')), collapse = '\r\n')
    od <- read(text, 'C3')
    expect_length(od$values, 96)
    expect_equal(unname(od$values[c('A1', 'H11', 'A12')]), c('0.1', '0.8', NA))
    expect_equal(od$bad[['B12']], 'OVRFLW')
    # numbers alone, from the selected well; the separator is found
    expect_equal(read('0,1 0,2\n0,3 0,4', 'B2')$values, c(B2 = '0.1', C2 = '0.3', B3 = '0.2', C3 = '0.4'))
    expect_equal(read('0.1,0.2')$values, c(A1 = '0.1', A2 = '0.2'))
    expect_equal(read('0.1;;0.3')$values, c(A1 = '0.1', A2 = NA, A3 = '0.3'))
    expect_equal(read(' 0.512 ', 'D4')$values, c(D4 = '0.512'))
    expect_equal(read('  1 2 3\nA 0.1 0.2 0.3\nB 0.4 0.5 0.6')$values[['B3']], '0.6')
    expect_equal(read('A\t0.1\nB\t0.2')$values, c(A1 = '0.1', B1 = '0.2'))
    expect_error(read('0.1\t0.2', 'A12'), 'does not fit')
    expect_error(read('abc'), 'no numbers')
    expect_error(read(''), 'no numbers')
})

test_that('labels made of digits stay text', {
    convert <- LinearityApp:::convert_text
    expect_identical(convert(c('001', '2', NA)), c('001', '2', NA))
    expect_identical(convert(c('1.10', '1.1')), c('1.10', '1.1'))
    expect_identical(convert(c('1', '2', NA)), c(1L, 2L, NA))
    expect_identical(convert(c('1.1000000000000001', '2')), c(1.1, 2))
    expect_identical(convert(c('1.1000000000000001', 'b')), c('1.1', 'b'))
    expect_identical(convert(c('T', 'F')), c('T', 'F'))
})

test_that('the plate filled in the app gives the same data as both files written from it', {
    layout <- layer_layout()
    conc <- 100 / 2^(0:6)
    layers <- list(sample.name = filled_layer(layout, 'sample.name', c('001', '002', '003'), per = 2),
                   sample.date = filled_layer(layout, 'sample.date', '12.12.2026'),
                   dilution = filled_layer(layout, 'dilution', c('1', '2.5')),
                   Lot = filled_layer(layout, 'Lot', c('A', 'B'), per = 3),
                   Run = filled_layer(layout, 'Run', '2'),
                   OD = filled_layer(layout, 'OD', format(seq(0.1, 2, length.out = 27), digits = 4)))
    data <- check_assay(LinearityApp:::layers_table(layout, conc, 7, layers))
    expect_null(problems_table(attr(data, 'problems')))
    expect_equal(data$sample.name[data$well %in% c('A3', 'A4', 'A6')], c('001', '001', '001'))
    expect_equal(data$dilution[data$well %in% c('B3', 'A6')], c(2.5, 2.5))
    expect_equal(data$conc[data$type == 'QC'], c(7, 7))

    path <- tempfile(fileext = '.xlsx')
    make_plate_maps(path, layout, conc, 7, layers)
    expect_equal(readxl::excel_sheets(path),
                 c('sample.name', 'sample.date', 'type', 'dilution', 'conc', 'Lot', 'Run', 'OD'))
    maps <- check_assay(read_assay(path))
    expect_equal(maps[names(data)], data, ignore_attr = TRUE)
    expect_null(problems_table(attr(maps, 'problems')))

    LinearityApp:::write_long_table(make_long_table(layout, conc, 'row', 7, layers), path)
    long <- check_assay(read_assay(path))
    expect_equal(long[names(data)], data, ignore_attr = TRUE)
})

test_that('what is missing on the plate is said', {
    layout <- layer_layout()
    od <- layout
    od[] <- '0.5'
    layers <- list(sample.name = NULL, dilution = filled_layer(layout, 'dilution', '1'),
                   Empty = LinearityApp:::fit_grid(NULL, layout), OD = od)
    data <- LinearityApp:::layers_table(layout, 100 / 2^(0:6), 7, layers)
    # samples without a name stay apart
    expect_setequal(data$sample.name[data$type == 'sample'], paste0('X', 1:4))
    expect_false('Empty' %in% names(data))
    problems <- paste(problems_table(attr(data, 'problems'), 'en')[[3]], collapse = ' ')
    expect_match(problems, 'named by their codes: X1, X2, X3, X4', fixed = TRUE)
    expect_match(problems, 'without a type are ignored', fixed = TRUE)
    # the marks of the file stay where nothing was given
    path <- tempfile(fileext = '.xlsx')
    layers$dilution[layout %in% 'X1'] <- NA
    make_plate_maps(path, layout, 100 / 2^(0:6), 7, layers)
    dilution <- LinearityApp:::read_grid(path, 'dilution')
    expect_equal(unname(dilution[1:2, 3]), c('X', '1'))
    expect_error(check_assay(LinearityApp:::layers_table(layout, 100 / 2^(0:6), 7, layers)), 'dilution factors')
})

plate_inputs <- list(size = '96', by = 'column', position = 'before', series_blank = 'B', start = 100, step = 2,
                     levels = 7, replicates = 2, samples = 4, sample_reps = 2, sample_dir = 'horizontal',
                     qc_levels = 0, export = 'maps')

test_that('the layers are filled, move with the layout and go to the file and to the import', {
    opened <- 0
    shiny::testServer(LinearityApp:::mod_template_server,
                      args = list(lang = 'en', show_import = function() opened <<- opened + 1), {
        do.call(session$setInputs, plate_inputs)
        nonce <- 0
        edit <- function(id, ...) {
            nonce <<- nonce + 1
            do.call(session$setInputs, stats::setNames(list(list(..., nonce = nonce)), paste0(id, '-edit')))
        }
        add <- function(id, text) {
            nonce <<- nonce + 1
            do.call(session$setInputs, stats::setNames(list(text), paste0(id, '-new')))
            do.call(session$setInputs, stats::setNames(list(nonce), paste0(id, '-add')))
        }
        value <- function(name, row, col) session$returned$layers()[[name]][[row, col]]

        add('layer_name', 'a\nb\nX')
        expect_match(output[['layer_name-palette']]$html, 'data-value="b"', fixed = TRUE)
        expect_no_match(output[['layer_name-palette']]$html, 'data-value="X"', fixed = TRUE)
        edit('layer_name', action = 'assign', wells = list('A3', 'A1'), value = 'a')
        expect_equal(unname(session$returned$layers()$sample.name['A', 1:4]), c(NA, NA, 'a', 'a'))
        # in order: the values that are not on the plate yet
        session$setInputs('layer_name-per' = 3)
        edit('layer_name', action = 'spread', wells = list('B3', 'C3', 'D3'))
        expect_equal(value('sample.name', 'D', 4), 'b')
        expect_match(output[['layer_name-count']]$html, '8/8', fixed = TRUE)
        expect_match(output[['layer_name-plate']]$html, 'A3: a', fixed = TRUE)
        # a value that is not on the list is refused
        edit('layer_name', action = 'assign', wells = list('A3'), value = 'z')
        expect_equal(value('sample.name', 'A', 3), 'a')

        add('layer_dilution', '1 1:10')
        edit('layer_dilution', action = 'cycle', wells = list())
        expect_equal(unname(session$returned$layers()$dilution[1:4, 3]), c('1', '10', '1', '10'))

        # the list under the map: the names are shown next to the dilutions, not the other way round
        expect_match(output[['layer_dilution-list']]$html, '<td>b</td>', fixed = TRUE)
        expect_no_match(output[['layer_name-list']]$html, 'Dilution', fixed = TRUE)
        fill <- function(...) {
            texts <- c(...)
            edit('layer_dilution', action = 'fill', over = 0, columns = 1, rows = unname(Map(function(w, x) {
                list(wells = w, text = x)
            }, names(texts), texts)))
        }
        dilutions <- function() unname(session$returned$layers()$dilution[1:4, 3])
        fill('A3 A4' = '1:20', 'B3 B4' = '', 'C3 C4' = 'abc', 'A1' = '7')
        expect_equal(dilutions(), c('20', NA, NA, '10'))
        expect_equal(value('dilution', 'A', 4), '20')
        expect_true(is.na(value('dilution', 'A', 1)))
        expect_match(output[['layer_dilution-palette']]$html, 'data-value="20"', fixed = TRUE)
        # one well of a sample: its row is split, and the refused text stays in its field
        fill('C3' = 'abc')
        fill('A4' = '5')
        expect_match(output[['layer_dilution-list']]$html, 'data-wells="A4" data-saved="5"', fixed = TRUE)
        edit('layer_dilution', action = 'cycle', wells = list())
        expect_equal(dilutions(), c('1', '10', '20', '5'))
        edit('layer_dilution', action = 'drop', wells = list(), value = '20')
        edit('layer_dilution', action = 'drop', wells = list(), value = '5')
        edit('layer_dilution', action = 'cycle', wells = list())
        expect_equal(dilutions(), c('1', '10', '1', '10'))

        # the layer of the user
        session$setInputs(layer_title = 'Type', layer_ok = 1)
        expect_match(output$layer_error$html, 'used by the app', fixed = TRUE)
        session$setInputs(layer_title = 'Lot', layer_ok = 2)
        add('custom_1', 'L1')
        edit('custom_1', action = 'assign', wells = list('A1', 'A3'), value = 'L1')
        expect_equal(value('Lot', 'A', 1), 'L1')
        session$setInputs('custom_1-replicates' = FALSE)
        edit('custom_1', action = 'erase', wells = list('A4'))
        expect_match(output[['custom_1-split']]$html, 'X1', fixed = TRUE)
        edit('custom_1', action = 'erase', wells = list('A3'))
        expect_null(output[['custom_1-split']])

        # the OD stay in place when the layout is shifted, the other layers move
        od <- ifelse(is.na(session$returned$layout()), '', '0.5')
        od[1:8, 1] <- od[1:8, 2] <- c(2, 1, 0.5, 0.25, 0.125, 0.06, 0.03, 0.01)
        expect_match(output[['od-count']]$html, '0/24', fixed = TRUE)
        session$setInputs('od-transfer' = 1)
        expect_null(session$returned$filled())
        session$setInputs('od-text' = paste(apply(od, 1, paste, collapse = '\t'), collapse = '\n'))
        edit('od', action = 'paste', wells = list())
        expect_equal(value('OD', 'A', 1), '2')
        session$setInputs(shift_right = 1)
        expect_equal(value('sample.name', 'A', 4), 'a')
        expect_equal(value('Lot', 'A', 2), 'L1')
        expect_equal(value('OD', 'A', 1), '2')
        expect_match(output[['od-problems_table']], 'without a type are ignored: A1', fixed = TRUE)
        # resetting the edits takes the shift back
        session$setInputs(reset = 1)
        expect_equal(value('sample.name', 'A', 3), 'a')

        session$setInputs('od-transfer' = 2)
        data <- session$returned$filled()$data
        expect_equal(opened, 1)
        expect_equal(nrow(data), 24)
        expect_equal(data$Lot[data$well == 'A1'], 'L1')
        expect_match(output[['od-status']]$html, 'Passed to Data import', fixed = TRUE)
        maps <- check_assay(read_assay(output$download))
        expect_equal(maps[names(data)], data, ignore_attr = TRUE)
        edit('od', action = 'erase', wells = list('A1'))
        expect_match(output[['od-status']]$html, 'was changed', fixed = TRUE)

        # the number of samples being typed (4, 1, 14) loses nothing; the values follow the samples
        session$setInputs(samples = 1)
        session$setInputs(samples = 14)
        expect_equal(value('sample.name', 'D', 3), 'b')
        session$setInputs(replicates = 3)
        expect_equal(value('sample.name', 'D', 4), 'b')
        session$setInputs(levels = 2)   # no such series: the values wait
        session$setInputs(levels = 5)
        # the samples stand under the standards: X1, X2 in G1:H2, X3, X4 in G3:H4
        expect_equal(unname(session$returned$layers()$dilution[7:8, 1]), c('1', '10'))
        expect_equal(unname(session$returned$layers()$dilution[7:8, 3]), c('1', '10'))

        # a value taken off the list leaves the plate, a deleted layer the data
        edit('layer_name', action = 'drop', wells = list(), value = 'b')
        expect_setequal(stats::na.omit(as.vector(session$returned$layers()$sample.name)), 'a')
        session$setInputs('custom_1-delete_ok' = 1)
        expect_named(session$returned$layers(), c('sample.name', 'sample.date', 'dilution', 'OD'))
    })
})

test_that('the plate of the Template step is loaded on the Data import step', {
    wells <- check_assay(read_assay(sample_path('bca_plate.xlsx')))
    filled <- shiny::reactiveVal(NULL)
    type <- shiny::reactiveVal('none')
    shiny::testServer(LinearityApp:::mod_import_server, args = list(lang = 'en', type = type, filled = filled), {
        filled(list(id = 1, data = wells, time = '10:00'))
        session$flushReact()
        # it waits for the type of analysis
        expect_match(output$empty$html, 'is ready', fixed = TRUE)
        type('ich_m10')
        session$flushReact()
        expect_equal(nrow(session$returned$data()), nrow(wells))
        expect_match(output$summary$html, 'passed at 10:00', fixed = TRUE)
        expect_equal(session$returned$state()$source, list(name = 'Template step', md5 = ''))
        # a plate passed again replaces the run after a confirmation
        filled(list(id = 2, data = wells[-1, ], time = '10:05'))
        session$flushReact()
        expect_equal(nrow(session$returned$data()), nrow(wells))
        session$setInputs(replace = 1)
        expect_equal(nrow(session$returned$data()), nrow(wells) - 1)
        # a data file takes its place
        session$setInputs(file = list(datapath = sample_path('griess.xlsx'), name = 'griess.xlsx'))
        expect_equal(nrow(session$returned$data()), nrow(load_sample('griess')))
    })
})

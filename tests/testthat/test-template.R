test_that('template uses the dilution step and number of levels', {
    t <- make_template(start = 100, step = 3, n.standard = 2, n.sample = 5, n.levels = 5)

    expect_equal(nrow(t), 2 * (5 + 1) + 5)
    expect_equal(names(t), c('sample.name', 'sample.date', 'type', 'dilution', 'conc', 'OD'))
    expect_equal(t$conc[1:5], signif(100 / 3^(0:4), 3))
    expect_equal(t$type[1:6], c(rep('standard', 5), 'blank'))
    expect_equal(sum(t$type == 'sample'), 5)
    expect_true(all(t$dilution[t$type == 'sample'] == 1))
})

test_that('default template has 7 two-fold levels', {
    t <- make_template()
    expect_equal(t$conc[1:7], signif(100 / 2^(0:6), 3))
})

test_that('invalid template parameters are rejected', {
    expect_error(make_template(step = 1), 'greater than 1')
    expect_error(make_template(start = 0), 'positive')
    expect_error(make_template(n.levels = 2), 'At least 3')
})

test_that('a filled template passes validation after an Excel round trip', {
    t <- make_template(start = 10, step = 2, n.standard = 2, n.sample = 3, n.levels = 6)
    path <- tempfile(fileext = '.xlsx')
    save_xlsx(t, path)
    back <- read_table(path)
    expect_true(all(is.na(back$OD)))

    back$OD <- c(rep(c(1.6, 0.85, 0.45, 0.25, 0.15, 0.1, 0.05), 2), 0.3, 0.5, 0.7)
    back$sample.name[back$type == 'sample'] <- c('A', 'B', 'C')
    expect_s3_class(check_input_file(back), 'data.frame')
})

test_that('standard rows can follow the samples', {
    t <- make_template(n.standard = 1, n.sample = 3, n.levels = 3, standards = 'after')
    expect_equal(t$type, c(rep('sample', 3), rep('standard', 3), 'blank'))
})

test_that('the number of standard levels is limited', {
    expect_error(make_template(n.levels = 1e9), 'No more than 384', class = 'lin_error')
    expect_error(make_template(n.levels = Inf), 'No more than 384', class = 'lin_error')
    expect_error(make_template(n.levels = 'many'), 'At least 3', class = 'lin_error')
    expect_length(LinearityApp:::standard_series(100, 2, 384), 384)
})

test_that('typed standard values are read in the order given', {
    parse <- LinearityApp:::parse_standard_values
    expect_equal(parse('100 50 12.3456'), c(100, 50, 12.3456))
    expect_equal(parse(' 1, 2.5, 10;40\t80 '), c(1, 2.5, 10, 40, 80))
    expect_equal(parse(LinearityApp:::format_standard_values(c(1000, 0.0123456, 7))), c(1000, 0.0123456, 7))
    expect_error(parse('2,5 1,25 0,6'), 'with a point', class = 'lin_error')
    expect_error(parse('2,5; 1,25; 0,6'), 'with a point', class = 'lin_error')
    expect_error(parse('10 abc 5'), 'abc', class = 'lin_error')
    expect_error(parse('10 5 0'), 'zero calibrator', class = 'lin_error')
    expect_error(parse('10 5 -1'), 'positive', class = 'lin_error')
    expect_error(parse('10 5 5 1'), 'Repeated standard values: 5', class = 'lin_error')
    for (x in list(NULL, '', '10 5')) expect_error(parse(x), 'At least 3', class = 'lin_error')
    expect_error(parse(paste(1:385, collapse = ' ')), 'No more than 384', class = 'lin_error')
})

test_that('the template is built from typed standard values', {
    shiny::testServer(LinearityApp:::mod_template_server, args = list(lang = 'en'), {
        session$setInputs(start = 100, step = 2, levels = 7, replicates = 2, samples = 4, standard_mode = 'series',
                          standard_values = '100, 50, 25, 12.5, 6.25, 3.12, 1.56')
        expect_equal(conc(), LinearityApp:::standard_series(100, 2, 7))
        edit <- function(well) session$setInputs(edit = list(action = 'empty', wells = list(well), nonce = well))

        # The same number of levels keeps the edits of the layout
        edit('A1')
        session$setInputs(standard_mode = 'values')
        session$setInputs(standard_values = '70 60 50 40 30 20 10')
        expect_equal(conc(), c(70, 60, 50, 40, 30, 20, 10))
        expect_true(is.na(layout()['A', 1]))
        # Values that cannot be read: an error, the table and the layout stay
        session$setInputs(standard_values = '70 60 x')
        expect_error(conc(), 'x')
        expect_match(output$standard_error$html, 'x. The last valid values are shown', fixed = TRUE)
        expect_match(output$standards, '70')
        # also after a visit to the other mode with another number of levels
        session$setInputs(standard_mode = 'series', levels = 5)
        expect_equal(params()$levels, 5)
        session$setInputs(standard_mode = 'values')
        expect_equal(params()$levels, 7)
        session$setInputs(standard_mode = 'series', levels = 7)
        session$setInputs(standard_mode = 'values')
        edit('A1')
        expect_true(is.na(layout()['A', 1]))

        # Another number of levels builds it again
        session$setInputs(standard_values = '1.2345, 10, 5', replicates = 3, export = 'long')
        expect_equal(sum(layout() == 'S1', na.rm = TRUE), 3)
        expect_false('S4' %in% layout())
        long <- LinearityApp:::read_table(output$download)
        expect_equal(as.numeric(long$conc[long$type == 'standard']), rep(c(1.2345, 10, 5), 3))

        session$setInputs(standard_mode = 'series')
        expect_equal(params()$levels, 7)
        expect_length(conc(), 7)
    })
})

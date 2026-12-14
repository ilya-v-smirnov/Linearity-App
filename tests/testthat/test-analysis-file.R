demo_path <- function() LinearityApp:::demo_analyses('en')[[1]]$path

test_that('an analysis file gives back the run, in any language', {
    state <- LinearityApp:::read_analysis(demo_path(), 'ru')
    # the standard reasons are stored as codes, the default titles are left out
    expect_equal(state$curve$exclusions, data.frame(key = c('C2', 'H1', 'H2'),
                                                    reason = c(tr('reason.outlier', 'ru'),
                                                               rep('Replicates disagree', 2))))
    expect_null(state$curve$xtitle)

    state$curve$exclusions <- rbind(state$curve$exclusions, data.frame(key = 'A1', reason = 'Своя "причина"'))
    state$report$comments <- 'Line 1\nСтрока 2: ≤ 5 μl'
    state$view$results_hidden <- 'OD.net'
    state$type <- 'custom'
    state$criteria <- qc_criteria(std_bias = 12.5, singlets = FALSE, edge_levels = 'fit')
    attr(state$data, 'problems') <- LinearityApp:::add_problem(
        list(), 'warning', LinearityApp:::loc_wells(c('A1', 'B2')), 'warning.od_not_numeric', value = 'x')
    path <- tempfile(fileext = '.json')
    LinearityApp:::write_analysis(state, path, 'ru')
    again <- LinearityApp:::read_analysis(path, 'en')
    expect_equal(again$curve$exclusions$reason,
                 c(tr('reason.outlier', 'en'), rep('Replicates disagree', 2), 'Своя "причина"'))
    expect_equal(problems_table(attr(again$data, 'problems')), problems_table(attr(state$data, 'problems')))
    for (part in c('data', 'criteria', 'analyte', 'type', 'background', 'options', 'rounding', 'view', 'report', 'check')) {
        a <- again[[part]]
        b <- state[[part]]
        if (part == 'background') a$exclusions <- b$exclusions <- NULL
        expect_equal(a, b, info = part)
    }
})

test_that('every example data file survives the analysis file', {
    files <- c('bca_plate.xlsx', 'griess.xlsx', 'elisa_smicb_comma.csv', 'bca_semicolon.csv')
    state <- LinearityApp:::read_analysis(demo_path())
    for (f in files) {
        data <- check_assay(read_assay(sample_path(f)))
        decoded <- LinearityApp:::encode_wells(data) |>
            jsonlite::toJSON(auto_unbox = TRUE, digits = NA, null = 'null', na = 'null') |>
            jsonlite::parse_json() |>
            LinearityApp:::decode_wells()
        attr(data, 'problems') <- NULL
        rownames(data) <- NULL
        expect_equal(decoded, data, info = f)
    }
})

test_that('a file that is not a valid analysis is refused with the reason', {
    key <- function(text) {
        path <- tempfile(fileext = '.json')
        writeLines(text, path, useBytes = TRUE)
        tryCatch({
            LinearityApp:::read_analysis(path)
            NULL
        }, lin_error = function(e) e$key)
    }
    expect_equal(key('not json'), 'analysis.error_format')
    expect_equal(key('"https://example.com/x.json"'), 'analysis.error_format')
    expect_equal(key('{"format": "other"}'), 'analysis.error_format')
    demo <- readLines(demo_path(), encoding = 'UTF-8')
    edit <- function(pattern, replacement) key(sub(pattern, replacement, demo))
    expect_equal(edit('"format_version": 1', '"format_version": 99'), 'analysis.error_newer')
    expect_equal(edit('"model": "4PL"', '"model": "system()"'), 'analysis.error_field')
    expect_equal(edit('"type": "ich_m10"', '"type": "none"'), 'analysis.error_field')
    # the wells are validated as those of a data file
    expect_equal(edit('"standard"', '"mystery"'), 'analysis.error_data')
    # a missing choice takes its default
    expect_null(edit('"model": "4PL",', ''))
})

test_that('the results of a saved run are checked when it is read', {
    state <- LinearityApp:::read_analysis(demo_path())
    expect_length(LinearityApp:::analysis_differences(state), 0)
    state$check$conc[1] <- state$check$conc[1] * 1.01
    state$check$accepted <- FALSE
    keys <- vapply(LinearityApp:::analysis_differences(state), `[[`, '', 'key')
    expect_equal(keys, c('analysis.diff_status', 'analysis.diff_conc'))
    state$check <- NULL
    expect_length(LinearityApp:::analysis_differences(state), 0)
})

test_that('the demonstration has one deviation of each kind', {
    state <- LinearityApp:::read_analysis(demo_path())
    r <- LinearityApp:::analysis_result(state)
    expect_true(r$quality$accepted)
    expect_equal(r$calibration_range, c(15.6, 1000))
    # the level whose replicates disagree is rejected while in the fit, and excluded it no longer widens the intervals
    expect_equal(state$curve$exclusions$key, c('C2', 'H1', 'H2'))
    kept <- state
    kept$curve$exclusions <- kept$curve$exclusions[1, ]
    kept <- LinearityApp:::analysis_result(kept)
    expect_equal(kept$calibration_range, c(15.6, 1000))
    width <- function(x) median(x$result$conc.upper / x$result$conc.lower, na.rm = TRUE)
    expect_lt(width(r), 1.3)
    expect_gt(width(kept), 2)
    flags <- function(sample, dilution) {
        r$result$flag[r$result$sample.name == sample & r$result$dilution == dilution]
    }
    expect_equal(unique(flags('Control 1', 2)), FLAGS$ok)
    expect_equal(sum(flags('Control 2', 10) == FLAGS$missing), 1)
    expect_equal(unique(flags('Control 4', 2)), FLAGS$below)
    expect_equal(unique(flags('Control 4', 10)), FLAGS$od_le_nc)
    expect_equal(unique(flags('Treated 3', 2)), FLAGS$above)
    expect_equal(unique(flags('Treated 4', 2)), FLAGS$no_solution)
    w <- assess_samples(r$result, r$calibration_range, r$quality$criteria)$warnings
    expect_setequal(vapply(w, `[[`, '', 'key'), c('quality.warn_cv', 'quality.warn_dilution'))
})

# The server of the app with its modules; the messages to the browser are not answered by testServer(), so the
# inputs a browser would send back are set here from the analysis
restore_inputs <- function(session, state, lang = 'en') {
    cr <- state$curve
    o <- state$options
    values <- list(
        `criteria-type` = state$type, `import-analyte` = state$analyte,
        `curve-model` = cr$model, `curve-weights` = cr$weights, `curve-at_blank` = cr$at_blank,
        `curve-use_interval` = cr$use_interval, `curve-xunits` = cr$units,
        `curve-xtitle` = LinearityApp:::x_axis_default(state$analyte, lang), `curve-ytitle` = tr('curve.ydefault', lang),
        `curve-background` = state$background$roles, `curve-bg_mode` = state$background$mode,
        `rounding-fun` = state$rounding$fun, `rounding-par` = state$rounding$par,
        `results-options-explore` = o$explore, `template-by` = state$view$by,
        `report-date` = as.Date(state$report$date), `report-title` = state$report$title,
        `report-operator` = state$report$operator, `report-plate` = state$report$plate,
        `report-type` = state$report$type, `report-comments` = state$report$comments,
        `report-comments_in_report` = state$report$comments_in_report
    )
    do.call(session$setInputs, values)
}

test_that('an example is loaded, restored by the steps and saved again as it was', {
    demo <- LinearityApp:::read_analysis(demo_path())
    shiny::testServer(function(input, output, session) LinearityApp:::app_server(input, output, session), {
        session$setInputs(`criteria-type` = 'none', `import-analyte` = '', `curve-model` = 'LRM',
                          `rounding-fun` = 'signif', `rounding-par` = 3)
        session$setInputs(`import-demo_elisa` = 1)
        restore_inputs(session, demo)
        expect_match(output[['import-summary']]$html, 'Analysis: IL-6 ELISA', fixed = TRUE)
        expect_null(output[['import-differences']])
        expect_match(output[['report-preview']]$html, 'TECHNICAL EXAMPLE', fixed = TRUE)
        expect_match(output[['report-analysis_ui']]$html, 'btn-analysis', fixed = TRUE)

        path <- output[['report-download_analysis']]
        expect_equal(basename(path), '2026-12-12_IL-6_analysis.json')
        saved <- LinearityApp:::read_analysis(path)
        for (part in setdiff(names(demo), c('saved', 'check'))) expect_equal(saved[[part]], demo[[part]], info = part)
        expect_equal(saved$check, demo$check, tolerance = 1e-4)

        # the type changed afterwards keeps the exclusions and the settings
        session$setInputs(`criteria-type` = 'colorimetric')
        expect_equal(LinearityApp:::read_analysis(output[['report-download_analysis']])$curve$exclusions$key,
                     c('C2', 'H1', 'H2'))

        # a new data file is a new analysis
        session$setInputs(`import-file` = list(datapath = sample_path('bca_plate.xlsx'), name = 'bca_plate.xlsx'))
        new <- LinearityApp:::read_analysis(output[['report-download_analysis']])
        expect_equal(nrow(new$curve$exclusions), 0)
        expect_equal(new$source$name, 'bca_plate.xlsx')
        expect_match(new$source$md5, '^[0-9a-f]{32}$')
        expect_null(output[['import-differences']])
    })
})

test_that('a loaded run is replaced only after a confirmation; a wrong file changes nothing', {
    analysis <- shiny::reactiveVal(NULL)
    shiny::testServer(LinearityApp:::mod_import_server, args = list(lang = 'en', analysis = analysis), {
        session$setInputs(file = list(datapath = sample_path('griess.xlsx'), name = 'griess.xlsx'))
        n <- nrow(session$returned$data())
        session$setInputs(analysis_file = list(datapath = sample_path('griess.xlsx'), name = 'griess.xlsx'))
        expect_null(analysis())
        session$setInputs(analysis_file = list(datapath = demo_path(), name = 'demo.json'))
        expect_null(analysis())
        expect_equal(nrow(session$returned$data()), n)
        session$setInputs(replace = 1)
        expect_equal(analysis()$file, 'demo.json')
        expect_equal(nrow(session$returned$data()), 90)
    })
})

test_that('what follows a restored choice does not replace the restored value', {
    run <- LinearityApp:::read_analysis(demo_path())
    run$id <- 1
    run$rounding <- list(fun = 'round', par = 0)
    run$options$explore <- TRUE
    run$options$above <- TRUE
    sent <- list()
    local_mocked_bindings(
        updateNumericInput = function(session, inputId, ..., value) sent[[inputId]] <<- value,
        updateCheckboxInput = function(session, inputId, ..., value) sent[[inputId]] <<- value,
        updateTextInput = function(session, inputId, ..., value) sent[[inputId]] <<- value,
        .package = 'shiny')
    shiny::testServer(LinearityApp:::mod_rounding_server, args = list(analysis = shiny::reactive(run)), {
        session$setInputs(fun = 'signif', par = 3)
        sent <<- list()
        session$setInputs(fun = 'round')
        expect_equal(sent$par, 0)
        # only once: the function changed by the user has its default digits
        session$setInputs(fun = 'signif')
        expect_equal(sent$par, 3)
    })
    analysis <- shiny::reactiveVal(NULL)
    shiny::testServer(LinearityApp:::mod_quant_options_server, args = list(analysis = analysis), {
        session$setInputs(explore = FALSE)
        analysis(run)
        session$flushReact()
        session$setInputs(explore = TRUE)
        expect_true(sent$above)
        expect_false(sent$below)
    })
    # a title typed by the user is not replaced by the default of the analyte
    run$curve$xtitle <- 'My axis'
    analyte <- shiny::reactiveVal('')
    analysis <- shiny::reactiveVal(NULL)
    shiny::testServer(LinearityApp:::mod_curve_server,
                      args = list(lang = 'en', data = shiny::reactive(shiny::req(analysis())$data),
                                  rounding = shiny::reactive(list(fun = signif, par = 3)), analyte = analyte,
                                  analysis = analysis), {
        session$setInputs(model = 'LRM', xtitle = tr('curve.xdefault'))
        analysis(run)
        session$flushReact()
        analyte('IL-6')
        session$flushReact()
        expect_equal(sent$xtitle, 'My axis')
        expect_equal(session$returned$exclusions()$key, c('C2', 'H1', 'H2'))
        expect_equal(session$returned$background_exclusions()$key, 'D3')
    })
})

test_that('the comments end the first page of the report when given', {
    r <- LinearityApp:::analysis_result(LinearityApp:::read_analysis(demo_path()))
    blocks <- function(comments) {
        LinearityApp:::report_blocks('short', date = '2026-12-12', title = 'T', method = '4PL',
                                     model_table = get_coef_ci(r$fit), result_table = r$result,
                                     diagnostics = LinearityApp:::report_run_diagnostics(r, 'ich_m10', NULL, 'en'),
                                     comments = comments)
    }
    type <- function(b) vapply(b, `[[`, '', 'type')
    with <- blocks('First\n\nSecond')
    end <- match('page_break', type(with))
    expect_equal(type(with)[end - 3:1], c('heading', 'text', 'text'))
    expect_equal(with[[end - 1]]$text, 'Second')
    for (none in list(NULL, '', ' \n ')) expect_length(blocks(none), length(with) - 3)
    # in Word the page breaks within the last line of the comments: no empty page after a full first page
    path <- tempfile(fileext = '.docx')
    LinearityApp:::write_report(with, path, ggplot2::ggplot())
    xml <- paste(readLines(unz(path, 'word/document.xml'), encoding = 'UTF-8', warn = FALSE), collapse = '')
    paragraphs <- strsplit(xml, '</w:p>', fixed = TRUE)[[1]]
    broken <- grep('w:type="page"', paragraphs, fixed = TRUE, value = TRUE)
    expect_length(broken, 1)
    expect_match(broken, 'Second', fixed = TRUE)
})

test_that('the examples of the menu exist and have a title in every language', {
    for (lang in supported_languages()) {
        for (demo in LinearityApp:::demo_analyses(lang)) {
            expect_true(file.exists(demo$path))
            expect_match(demo$id, '^[a-z0-9_]+$')
            expect_true(nzchar(demo$title))
        }
    }
    html <- as.character(LinearityApp:::mod_import_ui('import', 'ru'))
    expect_match(html, 'id="import-demo_elisa"', fixed = TRUE)
    expect_match(html, 'id="import-demo_smicb"', fixed = TRUE)
    expect_match(html, 'Импорт анализа', fixed = TRUE)
})

test_that('the example of real data holds the measurements of its data file and gives the saved results', {
    path <- system.file('examples', 'demo_smicb.json', package = 'LinearityApp', mustWork = TRUE)
    state <- LinearityApp:::read_analysis(path)
    original <- load_sample('elisa')
    for (col in c('type', 'sample.name', 'dilution', 'conc', 'OD')) {
        expect_equal(state$data[[col]], original[[col]], info = col)
    }
    expect_identical(state$curve$units, ', ng/ml')
    expect_length(LinearityApp:::analysis_differences(state), 0)
    r <- LinearityApp:::analysis_result(state)
    expect_identical(r$fit$model, 'LRM')
    expect_equal(r$calibration_range, c(0.078, 2.5))
    expect_match(state$report$comments, '10.1111/tan.70039', fixed = TRUE)
})

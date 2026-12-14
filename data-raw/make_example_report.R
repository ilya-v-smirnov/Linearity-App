# Writes the example report linked from the README and the user guide. Run from the package root after a change of the
# report or of the demonstration analysis (data-raw/make_demo.R):
#   Rscript data-raw/make_example_report.R
#
# docs/example-report.pdf: the short report of the synthetic IL-6 ELISA of the menu "Load an example", downloaded from
# the server of the app, so it is the file a user gets. The fonts are those of the computer (see pdf_fonts()).

pkgload::load_all(quiet = TRUE)

demo <- read_analysis(demo_analyses('en')[[1]]$path)

# The inputs a browser sends once the steps have restored the analysis
inputs <- list(
    `criteria-type` = demo$type, `import-analyte` = demo$analyte,
    `curve-model` = demo$curve$model, `curve-weights` = demo$curve$weights, `curve-at_blank` = demo$curve$at_blank,
    `curve-use_interval` = demo$curve$use_interval, `curve-xunits` = demo$curve$units,
    `curve-xtitle` = x_axis_default(demo$analyte, 'en'), `curve-ytitle` = tr('curve.ydefault', 'en'),
    `curve-background` = demo$background$roles, `curve-bg_mode` = demo$background$mode,
    `rounding-fun` = demo$rounding$fun, `rounding-par` = demo$rounding$par,
    `results-options-explore` = demo$options$explore, `template-by` = demo$view$by,
    `report-date` = as.Date(demo$report$date), `report-title` = demo$report$title,
    `report-operator` = demo$report$operator, `report-plate` = demo$report$plate, `report-type` = 'short',
    `report-comments` = demo$report$comments, `report-comments_in_report` = demo$report$comments_in_report
)

dir.create('docs', showWarnings = FALSE)
shiny::testServer(function(input, output, session) app_server(input, output, session), {
    session$setInputs(`criteria-type` = 'none', `import-analyte` = '', `curve-model` = 'LRM',
                      `rounding-fun` = 'signif', `rounding-par` = 3)
    session$setInputs(`import-demo_elisa` = 1)
    do.call(session$setInputs, inputs)
    stopifnot(file.copy(output[['report-download_pdf']], 'docs/example-report.pdf', overwrite = TRUE))
})

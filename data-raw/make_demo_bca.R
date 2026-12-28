# Creates the example analysis of total protein by the BCA assay of the menu "Load an example" (Data import step). Run
# from the package root:
#   Rscript data-raw/make_demo_bca.R
#
# inst/examples/demo_bca.json: the BCA assay of inst/extdata/bca_protein.csv, saved as by "Download analysis" (see
# R/analysis_file.R). The data are a run of 23.08.2024: preparations of recombinant proteins purified from cell culture
# medium, coded T1-T4, measured before their concentration. The measurements are not changed.

pkgload::load_all(quiet = TRUE)

source_file <- 'bca_protein.csv'
data <- check_assay(read_assay(file.path('inst/extdata', source_file)))

comments <- paste(
    paste('REAL DATA: total protein by the BCA assay, run of 23.08.2024. The samples are preparations of recombinant',
          'proteins purified from cell culture medium, coded T1-T4.'),
    '',
    paste('The model is four-parameter logistic, the blank is subtracted. Each sample was measured undiluted and at 1:2,',
          'in three wells each.'),
    '',
    'What to note:',
    paste('- All seven standard levels are accepted, the error of the standards is about 1%. The other models have a',
          'significant lack of fit: compare the models.'),
    '- The results of the two dilutions of each sample agree; see Result Summary.',
    sep = '\n'
)

no_exclusions <- data.frame(key = character(0), reason = character(0))
state <- list(
    source = list(name = source_file, md5 = ''),
    data = data,
    analyte = 'Protein',
    type = 'colorimetric',
    criteria = NULL,
    background = list(mode = 'subtract', roles = 'blank', exclusions = no_exclusions),
    curve = list(model = '4PL', weights = 'none', at_blank = 'range', use_interval = FALSE, interval_from = NA_real_,
                 interval_to = NA_real_, xtitle = NULL, units = ', mg/ml', ytitle = NULL, exclusions = no_exclusions),
    options = list(explore = FALSE, above = FALSE, below = FALSE, nondetects = FALSE, nd_method = 'fixed',
                   fixed_value = 0, lod_source = 'blank', lod_value = NA_real_, lod_divisor = 'lod_sqrt2'),
    rounding = list(fun = 'signif', par = 3),
    view = list(by = 'column', results_hidden = character(0), summary_hidden = character(0)),
    report = list(date = '2024-08-23', title = 'Example: total protein by the BCA assay (real data)', operator = '',
                  plate = '', type = 'short', comments = comments, comments_in_report = TRUE)
)
result <- analysis_result(state)
state$check <- analysis_check(result)
write_analysis(state, 'inst/examples/demo_bca.json')

# What the app shows on it
print(message_text(result$notes))
print(result$calibration_range)
print(quality_tables(result$quality)$standards)
print(table(result$result$flag))
print(quality_tables(result$quality))

# Creates the example analysis of soluble endoglin in cerebrospinal fluid of the menu "Load an example" (Data import
# step). Run from the package root:
#   Rscript data-raw/make_demo_seng.R
#
# inst/examples/demo_seng.json: the sandwich ELISA of soluble endoglin of inst/extdata/elisa_seng_csf.csv, saved as by
# "Download analysis" (see R/analysis_file.R). The data are a run of 29.03.2018: the standards, the blank wells and the
# CSF samples of the plate; the other samples of the plate are left out. The measurements are not changed. One sample
# number is corrected after the label of the tube: 30168 (30118 in the file of the run).

pkgload::load_all(quiet = TRUE)

source_file <- 'elisa_seng_csf.csv'
data <- check_assay(read_assay(file.path('inst/extdata', source_file)))

comments <- paste(
    paste('REAL DATA: soluble endoglin (sEng) in cerebrospinal fluid, one plate of a run of 29.03.2018. Sandwich',
          'ELISA: capture antibody 4E4, detection antibody 4C9 labelled with peroxidase. The samples are coded by',
          'numbers.',
          'The data are published in Smirnov et al., Scand J Clin Lab Invest 2018;78:515-523,',
          'doi:10.1080/00365513.2018.1516892.'),
    '',
    'The model is quadratic on log-log scales, the blank is subtracted.',
    '',
    'What to note:',
    paste('- All standard levels are accepted. The linear model on log-log scales also passes them, but its',
          'lack-of-fit test is significant: compare the models.'),
    '- The samples were measured once and the plate has no quality controls: precision and accuracy are not assessed.',
    paste('- A separate recovery test in CSF (run of 27.03.2018, three samples, 5 to 15 ng/ml added) gave a mean',
          'recovery of 81.6 % (SD 5.4): the true concentrations may be higher.'),
    sep = '\n'
)

no_exclusions <- data.frame(key = character(0), reason = character(0))
state <- list(
    source = list(name = source_file, md5 = ''),
    data = data,
    analyte = 'sEng',
    type = 'ich_m10',
    criteria = NULL,
    background = list(mode = 'subtract', roles = 'blank', exclusions = no_exclusions),
    curve = list(model = 'QRM', weights = 'none', at_blank = 'range', use_interval = FALSE, interval_from = NA_real_,
                 interval_to = NA_real_, xtitle = NULL, units = ', ng/ml', ytitle = NULL, exclusions = no_exclusions),
    options = list(explore = FALSE, above = FALSE, below = FALSE, nondetects = FALSE, nd_method = 'fixed',
                   fixed_value = 0, lod_source = 'blank', lod_value = NA_real_, lod_divisor = 'lod_sqrt2'),
    rounding = list(fun = 'signif', par = 3),
    view = list(by = 'column', results_hidden = character(0), summary_hidden = character(0)),
    report = list(date = '2018-03-29', title = 'Example: ELISA of soluble endoglin in CSF (real data)', operator = '',
                  plate = '', type = 'short', comments = comments, comments_in_report = TRUE)
)
result <- analysis_result(state)
state$check <- analysis_check(result)
write_analysis(state, 'inst/examples/demo_seng.json')

# What the app shows on it
print(message_text(result$notes))
print(result$calibration_range)
print(quality_tables(result$quality)$standards)
print(table(result$result$flag))

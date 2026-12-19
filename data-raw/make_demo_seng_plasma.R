# Creates the example analysis of soluble endoglin in blood plasma of the menu "Load an example" (Data import step). Run
# from the package root:
#   Rscript data-raw/make_demo_seng_plasma.R
#
# inst/examples/demo_seng_plasma.json: the sandwich ELISA of soluble endoglin of inst/extdata/elisa_seng_plasma.csv,
# saved as by "Download analysis" (see R/analysis_file.R). The data are a run of 02.07.2018, the whole plate. The prefix
# of the sample names is translated (P for plasma). The measurements are not changed.

pkgload::load_all(quiet = TRUE)

source_file <- 'elisa_seng_plasma.csv'
data <- check_assay(read_assay(file.path('inst/extdata', source_file)))

comments <- paste(
    paste('REAL DATA: soluble endoglin (sEng) in blood plasma of women with preeclampsia, run of 02.07.2018. Sandwich',
          'ELISA: capture antibody 4E4, detection antibody 4C9 labelled with peroxidase. The samples are coded by',
          'numbers.',
          'The data are published in Smirnov et al., Scand J Clin Lab Invest 2018;78:515-523,',
          'doi:10.1080/00365513.2018.1516892.'),
    '',
    'The model is quadratic on log-log scales, the blank is subtracted. Each sample was measured at 1:200 and 1:500.',
    '',
    'What to note:',
    paste('- Samples P76/1 and P79/1: the well at 1:200 is above the range. Their concentrations come from 1:500,',
          'about 4000 ng/ml, and cannot be compared between the dilutions.'),
    '- The other samples agree between the two dilutions; see Result Summary.',
    '- The standards are in two series. Each dilution of a sample has one well: the precision of samples is not assessed.',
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
    report = list(date = '2018-07-02', title = 'Example: ELISA of soluble endoglin in plasma (real data)', operator = '',
                  plate = '', type = 'short', comments = comments, comments_in_report = TRUE)
)
result <- analysis_result(state)
state$check <- analysis_check(result)
write_analysis(state, 'inst/examples/demo_seng_plasma.json')

# What the app shows on it
print(message_text(result$notes))
print(result$calibration_range)
print(quality_tables(result$quality)$standards)
print(table(result$result$flag))
print(result$result[result$result$sample.name %in% data$sample.name,
                    c('sample.name', 'dilution', 'conc', 'flag')])

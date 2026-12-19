# Creates the example analysis of soluble MICA in blood plasma of the menu "Load an example" (Data import step). Run
# from the package root:
#   Rscript data-raw/make_demo_smica.R
#
# inst/examples/demo_smica.json: the sandwich ELISA of soluble MICA of inst/extdata/elisa_smica.csv, saved as by
# "Download analysis" (see R/analysis_file.R). The data are a run of 15.10.2023 and belong to the study Stolbovaya et
# al., HLA 2025;105:e70039 (doi:10.1111/tan.70039). The empty wells of the plate are left out. The measurements are not
# changed.

pkgload::load_all(quiet = TRUE)

source_file <- 'elisa_smica.csv'
data <- check_assay(read_assay(file.path('inst/extdata', source_file)))

comments <- paste(
    paste('REAL DATA: soluble MICA in blood plasma (K2EDTA) of patients with prostate cancer, run of 15.10.2023. The',
          'data are published in Stolbovaya et al., HLA 2025;105:e70039, doi:10.1111/tan.70039. The samples are coded',
          'by numbers; all patients gave written informed consent. They are the samples of the sMICB example.'),
    '',
    'The model is linear on log-log scales, the blank is subtracted.',
    '',
    'What to note:',
    paste('- All standard levels are accepted, but the lack-of-fit test of the linear model on log-log scales is',
          'significant: compare the models.'),
    '- Many samples are below the range. The samples above it would need a higher dilution.',
    sep = '\n'
)

no_exclusions <- data.frame(key = character(0), reason = character(0))
state <- list(
    source = list(name = source_file, md5 = ''),
    data = data,
    analyte = 'sMICA',
    type = 'ich_m10',
    criteria = NULL,
    background = list(mode = 'subtract', roles = 'blank', exclusions = no_exclusions),
    curve = list(model = 'LRM', weights = 'none', at_blank = 'range', use_interval = FALSE, interval_from = NA_real_,
                 interval_to = NA_real_, xtitle = NULL, units = ', ng/ml', ytitle = NULL, exclusions = no_exclusions),
    options = list(explore = FALSE, above = FALSE, below = FALSE, nondetects = FALSE, nd_method = 'fixed',
                   fixed_value = 0, lod_source = 'blank', lod_value = NA_real_, lod_divisor = 'lod_sqrt2'),
    rounding = list(fun = 'signif', par = 3),
    view = list(by = 'column', results_hidden = character(0), summary_hidden = character(0)),
    report = list(date = '2023-10-15', title = 'Example: ELISA of soluble MICA in plasma (real data)', operator = '',
                  plate = '', type = 'short', comments = comments, comments_in_report = TRUE)
)
result <- analysis_result(state)
state$check <- analysis_check(result)
write_analysis(state, 'inst/examples/demo_smica.json')

# What the app shows on it
print(message_text(result$notes))
print(result$calibration_range)
print(quality_tables(result$quality)$standards)
print(table(result$result$flag))

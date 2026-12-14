# Creates the example analysis of real data of the menu "Load an example" (Data import step). Run from the package
# root:
#   Rscript data-raw/make_demo_smicb.R
#
# inst/examples/demo_smicb.json: the sandwich ELISA of soluble MICB of inst/extdata/elisa_smicb_comma.csv, saved as by
# "Download analysis" (see R/analysis_file.R). The data belong to the study Stolbovaya et al., HLA 2025;105:e70039
# (doi:10.1111/tan.70039); the units, the model, the limits and the recovery named in the comments are those of the
# article. The measurements are not changed.

pkgload::load_all(quiet = TRUE)

source_file <- 'elisa_smicb_comma.csv'
data <- check_assay(read_assay(file.path('inst/extdata', source_file)))

comments <- paste(
    paste('REAL DATA: soluble MICB in blood plasma (K2EDTA) of patients with prostate cancer, one plate of the study',
          'Stolbovaya et al., HLA 2025;105:e70039, doi:10.1111/tan.70039. The samples are coded by numbers; all',
          'patients gave written informed consent.'),
    '',
    'The model is that of the article: linear on log-log scales.',
    '',
    'What to note:',
    paste('- Standard 5 ng/ml: one of its two wells has no OD. The level is not accepted, so the range ends at',
          '2.5 ng/ml.'),
    '- The samples were measured once and the plate has no quality controls: precision and accuracy are not assessed.',
    '- Most samples are below the range. The samples above it would need a higher dilution.',
    paste('- The lowest standard, 0.078 ng/ml, is accepted on this plate. The article sets the LLOQ of the assay',
          'higher, at 0.156 ng/ml (0.312 ng/ml in a sample diluted 1:2).'),
    paste('- The article reports a mean recovery of 66.9 % in plasma (matrix effect): the true concentrations may be',
          'higher.'),
    sep = '\n'
)

no_exclusions <- data.frame(key = character(0), reason = character(0))
state <- list(
    source = list(name = source_file, md5 = ''),
    data = data,
    analyte = 'sMICB',
    type = 'ich_m10',
    criteria = NULL,
    background = list(mode = 'subtract', roles = 'blank', exclusions = no_exclusions),
    curve = list(model = 'LRM', weights = 'none', at_blank = 'range', use_interval = FALSE, interval_from = NA_real_,
                 interval_to = NA_real_, xtitle = NULL, units = ', ng/ml', ytitle = NULL, exclusions = no_exclusions),
    options = list(explore = FALSE, above = FALSE, below = FALSE, nondetects = FALSE, nd_method = 'fixed',
                   fixed_value = 0, lod_source = 'blank', lod_value = NA_real_, lod_divisor = 'lod_sqrt2'),
    rounding = list(fun = 'signif', par = 3),
    view = list(by = 'column', results_hidden = character(0), summary_hidden = character(0)),
    # No date: that of the run is not known, the app takes the current one
    report = list(date = NULL, title = 'Example: ELISA of soluble MICB in plasma (real data)', operator = '',
                  plate = '', type = 'short', comments = comments, comments_in_report = TRUE)
)
result <- analysis_result(state)
state$check <- analysis_check(result)
write_analysis(state, 'inst/examples/demo_smicb.json')

# What the app shows on it
print(message_text(result$notes))
print(result$calibration_range)
print(quality_tables(result$quality)$standards)
print(table(result$result$flag))

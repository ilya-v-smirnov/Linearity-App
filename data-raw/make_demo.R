# Creates the demonstration analysis of the menu "Load an example" (Data import step). Run from the package root:
#   Rscript data-raw/make_demo.R
#
# inst/examples/demo_elisa.json: a synthetic sandwich ELISA of IL-6 on a 96-well plate, saved as by "Download
# analysis" (see R/analysis_file.R). The true response is a 4PL curve; every well gets a proportional and an
# additive measurement error. The plate has one deviation of each kind, listed in the comments of the analysis.
#
# The examples of the menu are listed in inst/examples/demos.yml.

pkgload::load_all(quiet = TRUE)

# --- True response ------------------------------------------------------------
blank <- 0.050                      # OD of the wash-buffer blank
top <- 3.800                        # upper plateau
ec50 <- 300                         # pg/mL
slope <- 1.1
od_true <- function(conc) blank + (top - blank) * (conc / ec50)^slope / (1 + (conc / ec50)^slope)
measure <- function(od) od * (1 + rnorm(length(od), sd = 0.02)) + rnorm(length(od), sd = 0.002)

# --- Layout ---------------------------------------------------------------------
# Each type of well has its own part of the plate. The groups follow each other down the plate, the dilutions
# and the replicates go across it:
#   columns 1-2 standards S1-S8 | 3 blanks and zero calibrators | 4-6 samples 1:2 | 7-9 samples 1:10 | 10-12 QC
samples <- data.frame(name = c(paste('Control', 1:4), paste('Treated', 1:4)),
                      group = rep(c('Control', 'Treated'), each = 4),
                      conc = c(600, 500, 700, 12, 1200, 900, 4000, 9000))
std_conc <- standard_series(1000, 2, 8)
wells <- function(rows, cols, type, ...) {
    grid <- expand.grid(col = cols, row = rows)
    out <- data.frame(row = grid$row, col = grid$col, type = type, id = NA_character_, sample.name = NA_character_,
                      dilution = NA_real_, conc = NA_real_, true = NA_real_, group = NA_character_)
    values <- list(...)
    for (name in names(values)) out[[name]] <- values[[name]][match(out$row, rows)]
    out
}
qc_levels <- c('QC-L', 'QC-L', 'QC-M', 'QC-M', 'QC-H', 'QC-H')
qc_conc <- c(30, 30, 200, 200, 600, 600)
plate <- rbind(
    wells(1:8, 1:2, 'standard', id = paste0('S', 1:8), conc = std_conc, true = std_conc),
    wells(1:4, 3, 'blank', id = rep('B', 4), true = rep(0, 4)),
    wells(5:8, 3, 'zero', id = rep('Z', 4), true = rep(0, 4)),
    wells(1:8, 4:6, 'sample', id = paste0('X', 1:8), sample.name = samples$name, dilution = rep(2, 8),
          true = samples$conc / 2, group = samples$group),
    wells(1:8, 7:9, 'sample', id = paste0('X', 9:16), sample.name = samples$name, dilution = rep(10, 8),
          true = samples$conc / 10, group = samples$group),
    wells(1:6, 10:12, 'QC', id = qc_levels, dilution = rep(1, 6), conc = qc_conc, true = qc_conc)
)
plate$well <- paste0(LETTERS[plate$row], plate$col)
plate <- plate[order(plate$row, plate$col), ]

# --- Optical densities ------------------------------------------------------------
set.seed(20261212)
plate$OD <- measure(od_true(plate$true))
at <- function(...) match(c(...), plate$well)
od <- function(...) plate$OD[at(...)]

# --- One deviation of each kind -----------------------------------------------------
plate$OD[at('C2')] <- od('C2') * 1.30                                  # S3: outlier
plate$OD[at('H1', 'H2')] <- od_true(std_conc[8]) + c(-0.030, 0.030)    # S8: the replicates disagree
plate$OD[at('D3')] <- 0.092                                            # blank: elevated well
plate$OD[at('F12')] <- od_true(600 * 1.4)                              # QC-H: one well 40 % high
plate$OD[at('B9')] <- NA                                               # Control 2 at 1:10: no OD
plate$OD[at('C5')] <- od_true(700 / 2 * 1.55)                           # Control 3 at 1:2: high CV
plate$OD[at('D7', 'D8', 'D9')] <- blank - c(0.004, 0.007, 0.005)       # Control 4 at 1:10: OD <= blank
plate$OD[at('F4', 'F5', 'F6')] <- measure(od_true(rep(900 / 2 * 0.55, 3)))   # Treated 2 at 1:2: matrix effect
plate$OD[at('H4', 'H5', 'H6')] <- c(4.12, 4.18, 4.09)                  # Treated 4 at 1:2: above the plateau
plate$OD <- round(plate$OD, 3)

data <- plate[c('well', 'type', 'id', 'sample.name', 'dilution', 'conc', 'OD', 'group')]
rownames(data) <- NULL
data <- check_assay(normalize_table(data))

# --- The analysis --------------------------------------------------------------------
# Short enough to end the first page of the report
comments <- paste(
    'TECHNICAL EXAMPLE: synthetic data, only to demonstrate what the app can do. Not a real experiment.',
    '',
    paste('Plate: standards in columns 1-2, blanks and zero calibrators in column 3, samples in columns 4-9, quality',
          'controls in columns 10-12. The groups go down the plate, the dilutions (1:2, 1:10) go across it.'),
    '',
    'Deviations built in, one of each kind (Control 1 and Treated 1 have none):',
    '- S3, well C2: outlier, excluded. S8: the replicates disagree, the rejected level is excluded from the fit.',
    '- Blank, well D3: elevated OD, excluded. QC-H, well F12: outside the limits, the QC rule is still met.',
    '- Control 2, 1:10: no OD in one well. Control 3, 1:2: high CV of the replicates.',
    '- Control 4: below the range at 1:2, signal at the blank at 1:10, so no result.',
    '- Treated 2: the dilutions disagree. Treated 3, 1:2: above the range.',
    '- Treated 4, 1:2: OD above the plateau of the curve, no solution.',
    sep = '\n'
)

reasons <- exclusion_reasons('en')
state <- list(
    source = list(name = '', md5 = ''),
    data = data,
    analyte = 'IL-6',
    type = 'ich_m10',
    criteria = NULL,
    background = list(mode = 'subtract', roles = 'blank',
                      exclusions = data.frame(key = 'D3', reason = reasons[['bubble']])),
    # With the rule 'exclude' a signal at the blank is told as such, not as a signal outside the curve
    curve = list(model = '4PL', weights = '1/y2', at_blank = 'exclude', use_interval = FALSE, interval_from = NA_real_,
                 interval_to = NA_real_, xtitle = NULL, units = ', pg/ml', ytitle = NULL,
                 # S8 left in the fit would widen every confidence interval: its weight under 1/y2 is the largest
                 exclusions = data.frame(key = c('C2', 'H1', 'H2'),
                                         reason = c(reasons[['outlier']], rep('Replicates disagree', 2)))),
    options = list(explore = FALSE, above = FALSE, below = FALSE, nondetects = FALSE, nd_method = 'fixed',
                   fixed_value = 0, lod_source = 'blank', lod_value = NA_real_, lod_divisor = 'lod_sqrt2'),
    rounding = list(fun = 'signif', par = 3),
    view = list(by = 'column', results_hidden = character(0), summary_hidden = character(0)),
    report = list(date = '2026-12-12', title = 'Demonstration: IL-6 ELISA on a 96-well plate (synthetic data)',
                  operator = 'Demo', plate = 'DEMO-01', type = 'short', comments = comments,
                  comments_in_report = TRUE)
)
result <- analysis_result(state)
state$check <- analysis_check(result)
write_analysis(state, 'inst/examples/demo_elisa.json')

# What the app shows on it
print(message_text(result$notes))
print(result$calibration_range)
print(quality_tables(result$quality)$standards)
print(result$result[c('well', 'sample.name', 'dilution', 'OD', 'conc', 'conc.lower', 'conc.upper', 'flag')])
print(message_text(assess_samples(result$result, result$calibration_range, result$quality$criteria)$warnings))
print(get_coef_ci(result$fit))
print(table(result$result$flag))

# Creates two synthetic showcase runs. Run from the package root:
#   Rscript data-raw/make_showcase.R
#
# A sandwich ELISA on a 96-well plate in the plate workbook format. The true
# response is a 4PL curve; every well gets a proportional and an additive
# measurement error. The sheet "Scenarios" of each file lists what to expect.
#
# - data-raw/showcase_elisa.xlsx: the run as a whole is accepted, but each
#   part of it contains a typical deviation, so that every kind of result of
#   the app can be seen on one file.
# - data-raw/showcase_elisa_clean.xlsx: the same plate and the same random
#   draws without the deviations of the standards and the background that
#   call for a correction (S3, S8, well D3), so a report can be checked on a
#   run that needs no editing. All eight levels are accepted and the LLOQ is
#   S8 (7.8 pg/mL) instead of S7, so P07 and P10 get lower concentrations, and
#   the 4PL plateau is higher, so P09 gets higher ODs, to keep their scenarios.
#   The deviations of the samples and QC are kept.

pkgload::load_all(quiet = TRUE)

# --- True response ------------------------------------------------------------
blank <- 0.050                      # reagent blank OD
top <- 3.800                        # upper plateau
ec50 <- 300                         # pg/mL
slope <- 1.1
od_true <- function(conc) blank + (top - blank) * (conc / ec50)^slope / (1 + (conc / ec50)^slope)
measure <- function(od) od * (1 + rnorm(length(od), sd = 0.025)) + rnorm(length(od), sd = 0.003)

# --- Layout ---------------------------------------------------------------------
# Columns 1-2: standards S1-S8 (two series); column 3: background wells;
# columns 4-12: triplets of samples (X codes) and quality controls.
layout <- matrix(NA_character_, 8, 12, dimnames = list(LETTERS[1:8], 1:12))
layout[, 1] <- layout[, 2] <- paste0('S', 1:8)
layout[, 3] <- c('B', 'B', 'B', 'B', 'Z', 'Z', 'NC', 'NC')
triplet <- function(row, first_col, code) {
    layout[row, first_col + 0:2] <<- code  # nolint: assignment_linter.
}
for (r in 1:8) {
    triplet(r, 4, paste0('X', r))        # P01-P08 at dilution 2
    triplet(r, 7, paste0('X', r + 8))    # P01-P08 at dilution 10
}
triplet(1, 10, 'X17')                    # P09, dilution 2
triplet(2, 10, 'X18')                    # P10, dilution 2
triplet(3, 10, 'X19')                    # P09, dilution 10
triplet(4, 10, 'X20')                    # P10, dilution 10
triplet(5, 10, 'QC-L')
triplet(6, 10, 'QC-M')
triplet(7, 10, 'QC-H')
triplet(8, 10, 'X21')                    # P11, dilution 2

codes <- data.frame(id = paste0('X', 1:21),
                    sample = c(1:8, 1:8, 9, 10, 9, 10, 11),
                    dilution = c(rep(2, 8), rep(10, 8), 2, 2, 10, 10, 2))
qc <- data.frame(id = c('QC-L', 'QC-M', 'QC-H'), conc = c(30, 200, 600))
std_conc <- standard_series(1000, 2, 8)

make_showcase <- function(path, clean = FALSE) {
    set.seed(20261204)

    # --- Samples: true concentrations and scenarios ------------------------------
    # The LLOQ is S7 (15.6 pg/mL) in the full run and S8 (7.8 pg/mL) in the clean one;
    # P07 and P10 are placed relative to it
    samples <- data.frame(
        name = sprintf('P%02d', 1:11),
        group = c('Control', 'Control', 'Treated', 'Control', 'Treated',
                  'Treated', 'Control', 'Control', 'Treated', 'Treated', 'Control'),
        date = c('02.12.2026', '02.12.2026', '02.12.2026', '02.12.2026', '03.12.2026',
                 '03.12.2026', '03.12.2026', '03.12.2026', '03.12.2026', '03.12.2026', '03.12.2026'),
        conc = c(1500, 600, 900, 1200, 2000, 5000, if (clean) 50 else 100, 10, 20000,
                 if (clean) 18 else 36, 2000),
        case = c('Typical: within range at both dilutions',
                 'Typical; one well at 1:10 has no OD (Missing OD)',
                 'Typical: within range at both dilutions',
                 'High CV: one replicate at 1:10 is off',
                 'Dilution non-linear: matrix effect at 1:2 (recovery 60 %)',
                 'Above ULOQ at 1:2, within range at 1:10',
                 'Within range at 1:2, below LLOQ at 1:10',
                 'Below LLOQ at both dilutions, OD <= blank at 1:10',
                 'Above the plateau at 1:2 (no solution), above ULOQ at 1:10',
                 'Near LLOQ at 1:2 (edge CV limit), below LLOQ at 1:10',
                 'One dilution only; one replicate within range, two above ULOQ')
    )

    # --- Optical densities --------------------------------------------------------
    od <- matrix(NA_real_, 8, 12, dimnames = dimnames(layout))
    for (k in 1:8) od[k, 1:2] <- measure(od_true(rep(std_conc[k], 2)))
    od[, 3] <- c(measure(rep(blank, 4)), measure(rep(blank + 0.004, 2)), measure(rep(blank + 0.010, 2)))
    for (i in which(codes$id != 'X21')) {   # X21 is set below, so the random draws stay as they were
        s <- codes$sample[i]
        well_conc <- samples$conc[s] / codes$dilution[i]
        if (s == 5 && codes$dilution[i] == 2) well_conc <- well_conc * 0.6   # matrix effect
        od[which(layout == codes$id[i])] <- measure(od_true(rep(well_conc, 3)))
    }
    for (i in seq_len(nrow(qc))) od[which(layout == qc$id[i])] <- measure(od_true(rep(qc$conc[i], 3)))

    # --- Designed deviations ------------------------------------------------------
    if (!clean) {
        od['C', 2] <- od['C', 2] * 1.25                     # S3: outlier well (exclude it by a click)
        od['H', 1:2] <- od_true(std_conc[8]) + c(-0.030, 0.030)   # S8: replicates disagree, level rejected
        od['D', 3] <- 0.085                                 # reagent blank: one elevated well
    }
    # Default background: the mean of the reagent blanks as written (0.0575 in the full run)
    background <- mean(round(od[1:4, 3], 3))
    od[which(layout == 'X10')][3] <- NA                        # P02 at 1:10: no OD
    od[which(layout == 'X12')][2] <- od[which(layout == 'X12')][2] * 1.45   # P04 at 1:10: off replicate
    od[which(layout == 'X16')] <- background - c(0.0115, 0.0055, 0.0085)   # P08 at 1:10: at the blank
    # P09 at 1:2: above the upper asymptote of the 4PL (3.63 in the full run, 4.19 in the clean one)
    od[which(layout == 'X17')] <- if (clean) c(4.30, 4.35, 4.28) else c(3.96, 4.00, 3.93)
    # P10 at 1:2: spread near the LLOQ (CV between the limits 20 and 25 %); after the background the
    # wells give about these concentrations
    od[which(layout == 'X18')] <- od_true(if (clean) c(7.85, 7.95, 12.0) else c(15.7, 15.9, 23.0)) +
        background - blank
    od[which(layout == 'QC-H')][3] <- od_true(600 * 1.3)       # QC-H: one well 30 % high
    # P11 at 1:2: one replicate below ULOQ (S1, kept by every exclusion)
    od[which(layout == 'X21')] <- od_true(c(880, 1120, 1160))
    od <- round(od, 3)

    # --- Workbook -----------------------------------------------------------------
    make_plate_template(path, size = 96, start = 1000, step = 2, n.levels = 8, layout = layout, lang = 'en')
    wb <- openxlsx::loadWorkbook(path)
    openxlsx::writeData(wb, 'OD', as.data.frame(od), startCol = 2, startRow = 2, colNames = FALSE)
    openxlsx::writeData(wb, 'Samples',
                        data.frame(id = codes$id, name = samples$name[codes$sample],
                                   dilution = codes$dilution, date = samples$date[codes$sample],
                                   group = samples$group[codes$sample], case = samples$case[codes$sample]))
    openxlsx::setColWidths(wb, 'Samples', cols = 6, widths = 60)
    openxlsx::writeData(wb, 'QC', qc)

    standards <- if (clean) {
        data.frame(what = c('S1 (1000 pg/mL) near the plateau',
                            'S1-S8: no deviations'),
                   expected = c('Accepted with the 4PL; compare the models in the comparison table',
                                paste('All 8 levels accepted without exclusions; LLOQ is S8 (7.8 pg/mL),',
                                      'ULOQ is S1 (1000 pg/mL)')))
    } else {
        data.frame(what = c('S1 (1000 pg/mL) near the plateau',
                            'S3: second well about 25 % above the first',
                            'S8 (7.8 pg/mL): the replicates disagree'),
                   expected = c('Accepted with the 4PL; compare the models in the comparison table',
                                paste('Level S3 fails on CV; exclude the outlier with a click on the curve:',
                                      'S3 is accepted with a single result'),
                                'Level rejected for CV; LLOQ moves to S7 (15.6 pg/mL); run still accepted'))
    }
    background_rows <- if (clean) {
        data.frame(what = 'Four reagent blanks (B), two zero calibrators (Z), two negative controls (NC); no outliers',
                   expected = 'Separate roles; reagent blank used by default; nothing to exclude')
    } else {
        data.frame(what = c('Four reagent blanks (B), two zero calibrators (Z), two negative controls (NC)',
                            'Well D3 (B) elevated: 0.085 against about 0.050'),
                   expected = c('Separate roles; reagent blank used by default',
                                'Exclude it on the Background tab; the background and the experimental LOD drop'))
    }
    scenarios <- rbind(
        data.frame(part = 'Standards', standards),
        data.frame(part = 'Background', background_rows),
        data.frame(part = 'QC', what = 'Triplicates at 30, 200 and 600 pg/mL; one QC-H well 30 % high',
                   expected = '8/9 QC within limits: the 4-6-X rule is met'),
        data.frame(part = 'Samples', what = paste0(samples$name, ': ', samples$case),
                   expected = c('In range; low CV; dilutions agree',
                                'Missing OD; 2/3 wells used at 1:10',
                                'In range; low CV; dilutions agree',
                                'High CV at 1:10',
                                'Dilution non-linear',
                                '> ULOQ at 1:2 (not included); result from 1:10',
                                '< LLOQ at 1:10 (not included); result from 1:2',
                                if (clean) {
                                    paste('No result: < LLOQ at both dilutions; at 1:10 OD <= blank.',
                                          'Exploration mode: extrapolation and substitution below the LOD')
                                } else {
                                    paste('No result. At 1:10 No solution with the 4PL (below the lower asymptote),',
                                          'OD <= blank with the log-log models.',
                                          'Exploration mode: extrapolation and substitution below the LOD')
                                },
                                'No solution at 1:2, > ULOQ at 1:10: no result',
                                'CV between 20 and 25 % not flagged near LLOQ; < LLOQ at 1:10',
                                paste('With the 4PL or 5PL: > ULOQ in 2/3 wells. Result summary, rule for one usable',
                                      'replicate: Report the value gives P11 a result with precision not assessable;',
                                      'Withhold the result gives P11 no result')))
    )
    openxlsx::addWorksheet(wb, 'Scenarios')
    openxlsx::writeData(wb, 'Scenarios', scenarios,
                        headerStyle = openxlsx::createStyle(textDecoration = 'bold', fgFill = '#DDEBF7'))
    openxlsx::setColWidths(wb, 'Scenarios', cols = 1:3, widths = c(12, 70, 80))
    openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
}

make_showcase('data-raw/showcase_elisa.xlsx')
make_showcase('data-raw/showcase_elisa_clean.xlsx', clean = TRUE)

# LinearityApp — guide for AI agents

R package with a Shiny app for calibration (standard curve) analysis of plate assays (ELISA, BCA,
Griess): import → fit a curve → back-calculate samples → quality assessment → tables and Word/PDF report.
Every file in `R/` starts with a 2–4 line header (purpose, key functions, callers): read it, or
`grep -n "^# " R/*.R`, before opening a file. Every function has a roxygen block (`#'`).

## Do not read (large or generated)

- `man/*.Rd` (generated from roxygen — edit the `#'` comments in `R/` instead),
  `_site/`, `.Rhistory`, `tests/testthat/_snaps/`, `data-raw/real examples/`.
- `README.md`, `CONTRIBUTING.md` and `vignettes/` only when the task is about them. The user guide is
  `vignettes/user-guide.Rmd`, the methods and criteria `vignettes/methods.Rmd`, the comparison with drc and nls
  `vignettes/validation.Rmd` (site: `_pkgdown.yml`); update them when the behaviour they describe changes.
  A new exported function must be listed in `_pkgdown.yml`.
- `inst/i18n/*.yml` (990 lines each): grep for the key, do not read whole.

## Data flow (app_server.R)

| Step (tab) | Module file | Returns / calls |
|---|---|---|
| 1 Template | `mod_template.R` | `by`, `filled` (plate passed to step 2); plate layout via `plate.R`, `plate_map.R`, `plate_maps.R`, `template.R`; sub-tabs with the values of the wells (names, dates, dilutions, user columns, OD): `mod_layers.R` (browser side: `plate-editor.js`, `layer-list.js`), logic in `plate_layers.R` |
| criteria | `mod_quality.R` (`mod_criteria_server`) | `criteria` (see `qc_criteria()`, `criteria.R`), analysis `type` |
| 2 Data import | `mod_import.R` | `data`, `analyte`, `sheets`; reads with `io.R`, `plate.R`, validates with `validate.R`; plate map fill modes in `plate_fill.R` |
| 3 Standard curve | `mod_curve.R` | runs `calculate()`; returns `result`, settings, exclusions, `export_lock`, `sheets` |
| 4 Results | `mod_results.R` | result table (DT), handling outside the range (`mod_quant_options_*`) |
| 5 Summary | `mod_summary.R` | sample assessment tables, dilution linearity, QC |
| 6 Report | `mod_report.R` | `report_blocks()` → Word (`report_word.R`) / PDF (`report_pdf.R`) / Excel (`export_tables.R`) |

Saved analysis (`analysis_file.R`, JSON): `app_server.R` holds the `analysis` reactiveVal (`NULL` for a data
file), set by `mod_import.R` (Import analysis, examples of `inst/examples/demos.yml`); every module restores its own
inputs from it and returns its part as `state`, collected by `mod_report.R` (Download analysis). **A new input
that changes the results or the report must be added** to the module's `state`, its restore and to
`write_analysis()` / `read_analysis()`.

`mod_rounding.R` (rounding shown), `export_lock.R` (export buttons locked until units, background and
analyte are set) are shared by the steps.

## Core calculation: `calculate()` in `R/calibration.R`

1. Background: `background_summary()`, `subtract_nc()` — `background.R` (display: `background_ui.R`).
2. Standards: `calibration_pool()`, `split_standards()` (user exclusions, signal at the blank) — `standards.R`.
3. Fit: `fit_curve()` with models LIN/QUAD/LRM/QRM/4PL/5PL and weights — `models.R`.
4. Samples and QC: `inverse_predict_ci()` (`models.R`), `classify_wells()`, `well_values()`, `FLAGS`,
   `detection_limit()` — `well_flags.R`.
5. Quality: `assess_standards()`, `calibration_acceptance()` (`quality_standards.R`), `assess_run()`,
   `assess_qc()` (`quality.R`); samples: `assess_samples()` (`quality_samples.R`), replicate keys and
   groups (`replicates.R`), dilution linearity (`dilution.R`); criteria and limits (`criteria.R`).

Other: `exclusions.R` (effect of excluded standard points, refit), `verdict.R` (verdict box/texts),
`plots.R` (curve, residuals), `sample_plots.R` / `infographics.R` (sample figures, tiles),
`aggregate.R` (result tables, rounding, formats, abbreviations), `curve_display.R` (tables and labels
of the curve step, also used by the report), `mod_quality.R` (quality tables, criteria UI),
`report_diagnostics.R` / `report_tables.R` (pieces of `report_blocks()`), `i18n.R` (translations),
`run_app.R` (entry point). Front-end JS/CSS: `inst/app/www/`.

## Conventions

- Style: 4-space indent, single quotes, snake_case, lines ≤ 120 (`.lintr`); base pipe `|>`.
- All user-visible text goes through `tr(key, lang)` / `lin_message()`; add every new key to **both**
  `inst/i18n/en.yml` and `inst/i18n/ru.yml` with the same `{placeholders}` (checked by `test-i18n.R`).
- Errors for the user: `lin_abort()`; problems of input data: `add_problem()` (`plate.R`, `validate.R`).
- After changing roxygen comments or exports run `roxygen2::roxygenise()` (updates `man/`, `NAMESPACE`).
- The R files have no `Collate` order: top-level code must only define functions/constants.
- Results that were planned but failed are shown as absent (with a reason), not hidden.

## Commands (Windows: `"C:/Program Files/R/R-4.5.1/bin/Rscript.exe"`)

```r
testthat::test_local()                      # all tests (~minutes)
testthat::test_local(filter = 'quality')    # one test file: tests/testthat/test-quality.R
lintr::lint_package()
roxygen2::roxygenise()
shiny::runApp('.', port = 4321)             # preview config: .claude/launch.json
```

## Tests (`tests/testthat/`, helpers in `helper-setup.R`)

| Test file | Covers |
|---|---|
| `test-calculate.R` | `calibration.R`, `background.R`, `standards.R`, `well_flags.R` |
| `test-models.R` | `models.R`, `exclusions.R` |
| `test-quality.R` | `criteria.R`, `quality*.R`, `replicates.R`, `dilution.R` |
| `test-verdict.R` | `verdict.R` |
| `test-report.R` | `report.R`, `report_diagnostics.R`, `report_tables.R`, `report_word.R` |
| `test-export.R` | `report_pdf.R`, `export_tables.R` |
| `test-plate.R`, `test-plate-maps.R`, `test-template.R` | `plate.R`, `plate_maps.R`, `template.R` |
| `test-plate-layers.R` | `plate_layers.R`, `mod_layers.R`, the plate passed from step 1 to step 2 |
| `test-io.R`, `test-validation.R`, `test-i18n.R`, `test-aggregate.R` | `io.R`, `validate.R`, `i18n.R`, `aggregate.R` |
| `test-analysis-file.R` | `analysis_file.R`, restoring of a run by the modules, the demonstration |
| `test-app.R` | Shiny modules via `shiny::testServer()` |

Example data: `inst/extdata/` (made by `data-raw/make_examples.R`, `data-raw/make_showcase.R`); demonstration
analyses: `inst/examples/` (made by `data-raw/make_demo.R`, `make_demo_smicb.R`); example report: `docs/example-report.pdf`
(made by `data-raw/make_example_report.R`); README animation: `man/figures/demo.gif` (made by `data-raw/make_demo_gif.py`).

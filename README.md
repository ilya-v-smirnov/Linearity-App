# Linearity App

<!-- badges: start -->
[![R-CMD-check](https://github.com/ilya-v-smirnov/Linearity-App/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ilya-v-smirnov/Linearity-App/actions/workflows/R-CMD-check.yaml)
[![test-coverage](https://github.com/ilya-v-smirnov/Linearity-App/actions/workflows/test-coverage.yaml/badge.svg)](https://github.com/ilya-v-smirnov/Linearity-App/actions/workflows/test-coverage.yaml)
[![lint](https://github.com/ilya-v-smirnov/Linearity-App/actions/workflows/lint.yaml/badge.svg)](https://github.com/ilya-v-smirnov/Linearity-App/actions/workflows/lint.yaml)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE.md)
<!-- badges: end -->

## Overview

**Linearity App** is an open-source R package and Shiny app for quantifying analytes from microplate absorbance measurements in assays such as **sandwich ELISA, BCA and Griess**. Edit a 96- or 384-well plate layout and paste readings directly from a plate reader, or import an Excel workbook. The app fits and compares six calibration models, including 4PL and 5PL, and calculates dilution-adjusted concentrations with 95% confidence intervals. It flags wells outside the run-specific quantification range and checks calibration acceptance, replicate precision, quality controls and dilution linearity against configurable criteria.

Export results to Excel, generate Word or PDF reports, or save the data, settings and exclusions as a JSON file to reopen or share the analysis. The interface and reports are available in English and Russian.

[Open the online app](https://isapps.shinyapps.io/Linearity-App/) · [Install and run locally](#installation)

In the app, open **Data import → Load an example** and select **IL-6 ELISA, 96-well plate (synthetic)** to explore a complete analysis.

## Screenshots

**Standard curve.** The synthetic IL-6 ELISA example shows a weighted 4PL fit, the residuals, and the curve before and after excluding a standard well.

![Standard curve and weighted residuals for the synthetic IL-6 ELISA, with the excluded well marked by a red cross](.github/screenshots/standard-curve.png)

<details>
<summary>Plate editor and result summary</summary>

**Plate editor.** Assign wells on a 96-well plate and edit sample names, dilutions, absorbance readings and other metadata in their own tabs.

![Editable 96-well plate showing standards, samples and tabs for sample metadata and absorbance readings](.github/screenshots/plate-template.png)

**Result summary.** The same synthetic IL-6 ELISA shows quantification status, replicate precision, dilution linearity and quality control outcomes.

![Quality summary with quantification status, replicate CV, dilution linearity and quality control metrics](.github/screenshots/quality-summary.png)

</details>

## Features
- Editable 96- and 384-well plate layouts with sample names, dates, dilutions and custom metadata. Paste readings in the app or into the Excel template.
- Simple table format with only two required columns (`type`, `OD`); old files keep working
- Validation lists every problem in the file with the well or row where it occurs
- Explicit background correction: reagent blank, zero calibrator and negative control as separate roles; quality controls (QC) with recovery
- Calibration models: linear and quadratic on the original scale, log–log linear and log–log quadratic, four- and five-parameter logistic (4PL, 5PL)
- Weighting: 1/y, 1/y², 1/x, 1/x² or a variance function estimated from replicates
- Concentrations with 95 % confidence intervals (delta method)
- Comparison of models (AIC/BIC on the OD scale, R², back-calculated standards, lack-of-fit test)
- Exclusion of standard points by clicking on the curve, with a mandatory reason
- Quality assessment of each run (ICH M10 defaults, editable): back-calculated standards, quantification range for the current run, replicate CV, QC bias with the 4-6-X rule, dilution linearity, run verdict
- Provides standard curve and residual plots
- Flags samples outside the calibration range instead of extrapolating
- Exports results to Excel and can bundle all analysis tables in one workbook, with a sheet per table and filters on the result sheets
- Generates reports in Word (.docx) and PDF format
- Saves and reopens complete analyses as JSON, including settings, exclusions and comments
- English and Russian interface (`?lang=ru` in the URL or the language selector)

## Installation
Install the package from GitHub (R >= 4.1):

```r
install.packages("remotes")
remotes::install_github("ilya-v-smirnov/Linearity-App")
```

Run the app:

```r
LinearityApp::run_app()             # English
LinearityApp::run_app(lang = "ru")  # Russian
```

The calculations can also be used without the interface:

```r
library(LinearityApp)
path <- system.file("extdata", "bca_plate.xlsx", package = "LinearityApp")
data <- check_assay(read_assay(path))   # plate workbook or table
res <- calculate(data, model = "4PL", weights = "1/y2")
res$result                      # sample concentrations and flags
res$qc                          # quality controls (if any)
res$quality$accepted            # run verdict; see also res$quality$standards, $samples, $dilution
message_text(res$notes, "en")   # warnings
```

## How to Use - Brief Guideline

### 1. Generate a Data Template
- Choose the **template format**: *Plate (Excel)* (recommended) or *Table*.
- Set the parameters: start concentration, dilution step, number of standard levels and series, number of samples (and, for plates, sample replicates and plate size 96/384).
- Click **"Download Template"**.
- **Fill in the template in the app** on the other sub-tabs; what is given there is written to the file, and the rest stays marked `X`:
  - **Sample names**, **Dates**, **Dilutions**: type the values (a column copied from Excel can be pasted), select wells and click a value; or place the whole list on the samples in the order of filling, **In order** or **In a cycle** (e.g. the dilutions 1, 2, 4, 8 for each sample), each value for a number of samples in a row. A value reaches all the replicates of the sample unless this is unticked. A dilution is a factor: `10`, or `1:10`.
  - The same values can be typed **row by row** in the table under the plate map (all sub-tabs but OD): one row per sample (per well when the replicates are unticked or differ), next to what the other sub-tabs already say of it. `Enter` and the arrows move between the fields, the wells of the row are outlined on the map, and a column copied from Excel fills this field and those after it; its empty cells clear their fields, and a value that cannot be used stays marked in its field and is not put on the plate.
  - **+ Layer** adds a column of your own (e.g. a lot or a preparation), open to all used wells; it becomes a sheet or a column of the file. Additional columns are part of the identity of a sample: wells of one sample with different values are not replicates, and the tab says so.
  - **OD**: paste the grid of the plate reader (with or without the row letters and column numbers) and click **Pass to Data import**: the plate is analysed without a file. Samples without a name are then named by their codes (`X1`, `X2`, ...).
- The values stay in their wells while the layout is edited, move with it when it is shifted, and follow the sample numbers when it is built again from the parameters. The OD belong to the wells of the plate and never move. The template is kept only while the page is open: reloading it or changing the language starts a new one.

### 2. Fill In the Template

**Plate workbook** - one sheet per kind of information:

| Sheet | Content |
|-------|---------|
| `Layout` | well codes on the plate grid: `S1`...`Sn` standards, `B` reagent blank, `Z` (or `S0`) zero calibrator, `NC` negative control, `QC-L`/`QC-M`/`QC-H` quality controls, `X1`...`Xn` samples; empty wells are not used; wells with the same code are replicates |
| `OD` | optical densities pasted from the plate reader at the same positions (decimal comma accepted) |
| `Standards` | `level`, `conc` - filled in from the template parameters |
| `Samples` | `id`, `name`, `dilution` and any extra columns (e.g. `date`) |
| `QC` | `id`, `conc` - nominal concentrations (optional) |

The template generated in Russian has Russian sheet names; both languages are recognised on import. Column names and well codes are the same in all languages.

**Table** - one row per well. Required columns: `type` (`standard`, `sample`, `blank` — reagent blank, `zero` — zero calibrator, `NC` — negative control, `QC`) and `OD`; `conc` for standards and QC; optional `dilution` (default 1), `id`, `sample.name`, `well` and any metadata columns. The six-column format of earlier versions is accepted as is.

The background is the arithmetic mean OD of the wells chosen in **Standard curve → Background**, the same rule whatever the sign of the values. Reagent blank, zero calibrator and negative control are separate roles; combine them only if the method says so. By default the reagent blank is used; without it the zero calibrator; the negative controls only when the plate has neither — this keeps files of earlier versions, where `NC` meant the blank, working, and the import step and the warnings say so. The **Background** sub-tab of the standard curve step lists the wells used out of the wells of the chosen roles (e.g. `3/4`), their mean, SD and the value subtracted, and plots every background well next to the calibrators as measured (from the lowest level), so that the scatter of the blanks can be judged against their signal. **Click a background well** on this plot to exclude it with a reason (a red cross; click again to restore it); excluded wells are listed and reported. The results keep the OD as measured (`OD`) and after the correction (`OD.corrected`).

### 3. Import Data
- Choose the **type of analysis** and enter the **analyte** (e.g. `IL-6`): the file can be loaded only once both are given. The analyte is shown in the report and in the names of the exported files; cleared later, the data are kept but nothing is exported until it is given again.
- Click **"Browse"** and choose the file; the format is recognised automatically.
- All problems are listed in a table with the well or row where they occur. Errors stop the analysis, warnings do not.
- **Import analysis** opens an analysis saved on the Report step (see below): the data, the settings, the excluded wells with their reasons, the fields of the report and the comments. The data file is not needed. The sub-tab **Comments** appears and shows the same text as that of the Report step. When this version of the app gives other results than those saved in the file (a difference of more than 0.1 %), a warning says which. A data file loaded afterwards starts a new analysis: the exclusions, the units, the comments and the fields of the report are cleared.
- **Load an example** opens a complete demonstration run: a synthetic IL-6 ELISA on a 96-well plate with one deviation of each kind, described in its comments. It is no real experiment.

### 4. Analyze Standard Curve
- Navigate to the **Standard Curve** tab.
- View the **fitted curve** and the **residuals plot**.
- Choose the model:

  | Model (code) | Equation | Scales |
  |--------------|----------|--------|
  | Linear (`LIN`) | OD = a + b·C | original |
  | Quadratic (`QUAD`) | OD = a + b·C + c·C² | original |
  | Log–log linear (`LRM`) | log10(OD) = a + b·log10(C) | log10 conc / log10 OD |
  | Log–log quadratic (`QRM`) | log10(OD) = a + b·log10(C) + c·[log10(C)]² | log10 conc / log10 OD |
  | 4PL | OD = d + (a − d) / (1 + (C/c)^b) | OD linear, concentration log |
  | 5PL | OD = d + (a − d) / (1 + (C/c)^b)^g | OD linear, concentration log |

  `C` is the concentration and `OD` the background-subtracted signal. The intercept of the Linear model is estimated freely. In R, `calculate(data, "LRM", linear = TRUE)` (and the same for `QRM`) still fits on the original scale, as `LIN` and `QUAD`.
- A **quadratic curve that turns within the standards** (vertex `C* = −b/(2c)` strictly inside the range; for the log–log quadratic on the log10 scale of `C`) gives two concentrations for one OD. The app then reports `Non-monotonic within calibration range` and calculates no concentrations; the curve and the residuals stay on view. Choose another model, or tick **Set a monotonic interval** and enter bounds on one side of the turning point: the curve is inverted on that branch only, the quantification range is limited to the interval, and standard levels outside it are marked `outside the interval` (`calculate(..., interval = c(1, 3))` in R). A zero quadratic coefficient gives the linear inverse; a horizontal line has no inverse.

  In the logistic models `a` is the response at zero concentration, `d` at infinite concentration, `b` the slope factor and `g` the asymmetry. In the 4PL `c` is the concentration at the midpoint of the response, (a + d) / 2: the EC50, and the inflection point on the log scale of the concentration. In the 5PL `c` is a scale parameter, not the EC50: the response at C = c is d + (a − d) / 2^g, the midpoint only when g = 1. The concentration at the midpoint of the response, C50 = c · (2^(1/g) − 1)^(1/b), is shown as a row of its own in the coefficients of a 5PL, with its confidence interval. They are fitted with the Levenberg-Marquardt algorithm (`minpack.lm`) from several starting points; the fits agree with the `drc` package.
- Choose the **weighting**. For the log–log models weighting is usually not needed (the other weights are converted to the scale of log10(OD), so `1/y²`, a constant CV, gives equal weights there); for Linear, Quadratic, 4PL and 5PL `1/y²` or the variance function estimated from replicates (`1/y^θ`) is recommended.
- The **comparison of models** fits every model, with the chosen weighting, to the common set of calibration wells (background-subtracted standards after your exclusions), whichever model is selected. Each model uses all wells it can: the log–log models leave out wells with OD ≤ blank, the others keep them. The table shows AIC and BIC (on the OD scale, so log–log, original-scale and logistic models are comparable), R², the mean and maximum error of back-calculated standards (wells without a back-calculated concentration are counted in **Not back-calculated**) and the lack-of-fit p-value. While all models use the same wells, the model with the lowest AIC is marked; otherwise a **Wells used** column (e.g. `15/16`) and a note naming the left-out wells replace the mark, because AIC values on different data are not comparable.
- **Exclude a standard point** by clicking on it and entering a reason; excluded points are shown as red crosses, listed with their reasons and reported. Click a cross to restore the point. After an exclusion the model is refitted: the curve on all standards stays on the plot as a dashed line, and a tab **Original vs refitted** appears (it is removed when all points are restored). It compares the two calibrations - the coefficients (`Coef`, `Original`, `Refitted`), the back-calculated concentration and relative error of every standard under each model, and the mean and maximum absolute relative error and the number of standards meeting the acceptance criteria. The refitted model is the one accepted: it is used for the results and its parameters go to the report, together with the comparison (detailed report).

### 5. View and Export Results
- The **Results** table displays calculated analyte concentrations.
- Concentrations are calculated by inverting the fitted standard curve and multiplying by the dilution factor; `C.low` and `C.up` give the 95 % confidence interval (uncertainty of the curve and of a single OD measurement). An interval whose limits differ by more than the highest and the lowest standards do (as a ratio) does not locate the concentration: its limits are left empty (a dash in the report), and a warning gives the number of such wells.
- The tables use short column names, valid in R and explained under each table and on the **Legend** sheet of the exports. `C` holds only values within the accepted range and is the only column used for the sample result. `C.est` appears with the **Exploration mode** (sidebar group **Outside the curve**) and holds every value of the well: those of `C`, extrapolated and substituted values and values of a calibration that was not accepted; `VS` tells them apart. Without the mode the result holds only the values within the accepted range.
- Options of the exploration mode (the switch in the sidebar group **Outside the curve**, which folds with a click on its title; `calculate(..., explore, extrapolate, lod, substitution, fixed_value)` in R). Each option appears when the choice above it asks for it:
  - extrapolation above the highest and below the lowest calibrator, both ticked when the mode is switched on;
  - **Assign values to non-detects** (off: these wells have no value in `C.est`), with two ways:
    - a **fixed value** (default 0), given to the wells with OD <= blank; the other wells below the lowest calibrator keep their extrapolated value;
    - **from the limit of detection** (LOD), given to the wells below the LOD (including those with OD <= blank); the extrapolation below then stops at the LOD, since below it the signal cannot be told from the background. The LOD, a concentration in the well, is **experimental** — f⁻¹(3 SD) of the background wells subtracted, from at least three wells, an estimate of the run, not a validated limit — or **known** for the method. It is used only on a curve that increases with the concentration and below the lowest calibrator of the range. The value is LOD/√2 or LOD/2 (Hornung and Reed, 1990: LOD/√2 for data of moderate skewness, LOD/2 for highly skewed data).
  - The value is a concentration in the well, multiplied by the dilution factor and marked `Subst`. It is checked in the well: a value that is not below the lowest calibrator of the range, or not below every extrapolated value, gets a warning among the warnings of the Results step. On a decreasing curve (competitive assays) nothing is substituted.
  - Substituted values are shown in `C.est` and the plots, but do not enter the precision and the dilution linearity of the exploratory values: a constant has no spread and, multiplied by the dilution factor, rises with the dilution. The report states the options and the LOD with its origin.
- Each sample well has three independent statuses:
  - **Range status** (`RS`): `OK`, `Below`, `Above`, `OD <= blank`, `No solution`, `Missing OD`, `Background unavailable` or `Range not accepted`;
  - **Value source** (`VS`): `Interp` (interpolated), `Extrap` (extrapolated), `Subst` (substituted below the detection) or `None` (no estimate), the same in every language;
  - **Included in sample result** (`Inc`): whether the well is used for the result of the sample.
- Quality controls are shown in a separate table with nominal and measured concentration and recovery (%).
- Warnings about excluded standards and unquantified samples are shown above the tables and in the report. With the exploration mode, the warning on the wells without a concentration within the range also says what they got in `C.est` (extrapolated, substituted) and which are left without a value; they still count, since `C.est` is not a reportable concentration.
- Click **"Download Results"** to export as Excel or CSV. The tables and the cells of the workbook keep the OD, the concentrations and the recovery at full precision; only what they show is rounded: the OD (`OD`, `OD.net`) to 4 significant figures, the concentrations as chosen under **Rounding**, the recovery to 0.1 % (more near a limit). A signal just above the background therefore stays visible in `OD.net` (`0.00004` reads `4.000e-5`, not `0.0000`), and an exported value can be re-used without the loss of the rounding.

### 6. Check the Quality of the Run
The quality assessment is split between two steps:

- **Standard curve → Model parameters** shows the verdict of the run (accepted or rejected, run-specific quantification range, number of accepted standard levels), the model coefficients, the back-calculated standards and the quality of the curve. The acceptance criteria of the standards are in the sidebar of this step.
- **Result Summary** assesses the samples. The columns ticked under **Group results by** define the rows of the summary. Only wells with `Inc = Yes` enter the mean, SD, CV, plots and the comparison of dilutions; `In.N` shows the wells within the accepted range out of all wells (`1/2`). The CV is computed within a row and a dilution (flag `High CV`), and a row with several dilutions shows the worst of them; with one usable well the precision is `Not assessable`. The method decides whether such a sample reports the value of that well or withholds the result (**Sample with one usable replicate**). The dilutions of a sample are compared within the rows without the dilution column (flag `Dilution non-linear`). The table of the dilutions lists every sample measured at two or more dilutions with its **Measured dilutions** (range and number) and the number of **Compared dilutions** (those with values), and each dilution below it with the reason when it is not compared: a sample measured at two dilutions without any value (`0` compared) is told apart from a sample measured at a single dilution, which is not listed. The **Table** tab shows the summary with flags, the dilution linearity and the quality controls; the **Infographics** tab shows summary tiles, the concentrations of each group with mean ± SD, the CV of the replicates against the limit, the wells by quantification status, the dilution linearity and the accuracy of the QC. The acceptance criteria of the samples, QC and dilutions are in the sidebar of this step.

| Check | How | Default limit (ICH M10, ligand binding assays) |
|-------|-----|-------------------------------------------------|
| Standards | bias of the mean back-calculated concentration of each level; CV of the back-calculated concentrations of the replicates | ±20 % (±25 % at the lowest and highest level); CV ≤ 20 % (25 %) |
| Back-calculation | each level counts its wells: planned, measured, fitted and back-calculated (`Back-calculated wells`, e.g. `1/2`). A fitted well without a concentration (e.g. OD outside the fitted asymptotes) makes the level `Incomplete back-calculation`, which is not accepted; the bias then uses the back-calculated wells and the CV is unavailable. A level planned in replicate that keeps one result (the others excluded or without an OD) is accepted by its bias, marked `single result`. A level planned as a single well is accepted by its bias if **Accept single-well standard levels** is ticked | — |
| Calibration | number of accepted standard levels | ≥ 75 % and ≥ 6 levels |
| Run-specific quantification range | By default, the lowest and highest accepted calibrator concentrations in the run. The result codes `< LLOQ` and `> ULOQ` refer to these operational bounds. | — |
| Quality controls | bias of each QC well; rule: ≥ 2/3 of all QC and ≥ 50 % of each level within limits | ±20 % (±25 % near the run-specific range bounds) |
| Samples | mean and SD of the wells used in each row of the summary, CV of the replicates within a dilution; flag `High CV` | CV ≤ 20 % (25 % near the run-specific range bounds) |
| Dilution linearity | for samples with used wells at two or more dilutions: deviation of each dilution from the mean and CV between dilutions; flag `Dilution non-linear` | ±20 %, CV ≤ 20 % |
| Curve | R², residual standard error, lack-of-fit test | warning if R² < 0.99 or lack of fit p < 0.05 |

The app assesses the quantification range from the calibration of a single run. Validation of method-level quantification limits across independent runs is a separate step.

The run is rejected if the calibration or the QC rule fails; replicate CV, dilution linearity and curve quality give warnings. For chromatographic assays use 15 % / 20 %; the quantification range can also be set to all standards used in the fit. From the console, `assess_samples(res$result, res$calibration_range, group_vars = c("sample.name", "dilution"))` assesses the samples with any grouping.

### 7. Generate a Summary Report
- Navigate to the **Report** tab, enter an **experiment title** and download the report as **Word** or **PDF** (the same content; the PDF is drawn with the fonts installed on the computer).
- **Download all tables (Excel)** saves every table of the app in one workbook: each on a sheet named as the table in the app, with all its columns (also those hidden on the Results and Result Summary steps). The sheets of the results, the quality controls and the result summary have filters and a frozen header; a table the design plans but without a result says why on its sheet.
- The sub-tab **Comments** holds technical comments on the run; with **Include the comments in the report** they end the first page of the Word and PDF report.
- **Download analysis** saves the run as one `.json` file: the imported data and all the settings, exclusions, fields of the report and comments, to go on with it later or to pass it on. It is available as soon as data are loaded, also while the other exports are locked. The template is not a part of it. The operator and the comments are stored as plain text.

The panel of the parameters on the left folds with the button in its corner, so that the tables, plate maps and plots take the whole width; the choice applies to all the steps and is kept in the browser.

See the [User Manual](inst/app/www/user-manual.pdf) for detailed instructions.

## Sample Data Sets
Example files are installed with the package (`system.file("extdata", package = "LinearityApp")`):

| File | Assay |
|------|-------|
| `bca_plate.xlsx` | BCA assay in the plate format (same measurements as `bca_semicolon.csv`) |
| `bca_semicolon.csv` | BCA assay, protein concentration (semicolon-separated CSV) |
| `elisa_smicb_comma.csv` | Sandwich ELISA, soluble MICB in plasma (comma-separated CSV) |
| `griess.xlsx` | Griess assay, nitrite production by immune cells (Excel) |
| `invalid/*.xlsx` | Files with typical input errors for testing the validation |

The menu **Load an example** of the app opens the analysis files of `inst/examples` (made by `data-raw/make_demo.R`). To add one, save it there with **Download analysis** and list it in `inst/examples/demos.yml`.

## CSV Format Options
- **Comma-separated (,)** uses a dot (.) as a decimal separator.
- **Semicolon-separated (;)** uses a comma (,) as a decimal separator.

## Development

```r
# install development tools
install.packages(c("roxygen2", "testthat", "covr", "lintr"))

roxygen2::roxygenise()        # update NAMESPACE and documentation
testthat::test_local()        # run tests
covr::package_coverage()      # test coverage
lintr::lint_package()         # static code analysis
```

Run the app from the source tree without installing: `shiny::runApp()` (uses `app.R`).

Continuous integration (GitHub Actions) runs `R CMD check` on Windows, macOS and Linux, measures test coverage (minimum 80 %) and runs `lintr` on every pull request, with fixed versions of R and the packages. The current versions are checked weekly (`latest-packages`).

Deployment to shinyapps.io: `rsconnect::deployApp()` from the project folder. The package versions are taken from the local library, so update it and check the app before publishing. `.rscignore` lists the files that are not uploaded (tests, documentation, `data-raw/`): add new files that the app does not need.

### Project structure

| Path | Content |
|------|---------|
| `R/calibration.R` | `calculate()`: the whole calculation of a run |
| `R/background.R`, `R/standards.R`, `R/well_flags.R` | background subtraction, standards used for fitting, flags and values of wells |
| `R/models.R` | calibration models, weighting, inverse prediction with confidence intervals, model comparison |
| `R/criteria.R` | acceptance criteria and their presets |
| `R/quality.R`, `R/quality_standards.R`, `R/quality_samples.R` | run verdict and QC, standards, samples |
| `R/replicates.R`, `R/dilution.R` | replicate sets, dilution linearity |
| `R/io.R`, `R/plate.R`, `R/validate.R`, `R/template.R` | reading (table and plate formats), validation, templates |
| `R/aggregate.R`, `R/plots.R` | summary tables, plots |
| `R/report.R`, `R/report_diagnostics.R`, `R/report_tables.R`, `R/report_word.R` | content of the report, Word report |
| `R/report_pdf.R`, `R/export_tables.R` | PDF report, workbook of all tables |
| `R/analysis_file.R` | analysis file: saving and restoring a run, examples of the menu |
| `R/i18n.R`, `inst/i18n/*.yml` | translations |
| `R/app_*.R`, `R/mod_*.R` | Shiny application and modules |
| `R/export_lock.R`, `R/curve_display.R` | export buttons shared by the steps, display helpers of the standard curve step |
| `inst/extdata`, `inst/examples`, `data-raw` | example data, demonstration analyses and the scripts that create them |
| `tests/testthat` | automated tests |

### Adding a language
Copy `inst/i18n/en.yml` to `inst/i18n/<code>.yml`, translate the texts (keep the keys and `{placeholders}`) and add the code to `supported_languages()` in `R/i18n.R`. The tests check that all dictionaries have the same keys and placeholders.

## License
This project is licensed under the MIT License.

## Contact
For questions or issues, open a GitHub issue or contact the developer at **smirnov.iv.mail@gmail.com**.

# User guide

Linearity App takes a plate assay (ELISA, BCA, Griess and similar) from
the plate layout to a report in six steps, one per tab. This guide
follows the tabs. The equations, the treatment of the background and the
acceptance criteria are described in [Methods and acceptance
criteria](https://ilya-v-smirnov.github.io/Linearity-App/articles/methods.md).

To see a complete run first, open **Data import → Load an example** and
select **IL-6 ELISA, 96-well plate (synthetic)**. It is a synthetic
experiment with one deviation of each kind, described in its comments.
**sMICB ELISA, plasma samples (real data)** is a plate of a published
study ([Stolbovaya et al., 2025](https://doi.org/10.1111/tan.70039)).

The buttons **Back** and **Next** (`Alt+←`, `Alt+→`) lead through the
steps. The panel of parameters on the left folds with the button in its
corner. The language is chosen at the top right or with `?lang=ru` in
the URL.

## 1. Template

![Editable 96-well plate with standards, samples and tabs for names,
dates, dilutions and
absorbance](../reference/figures/plate-template.png)

Editable 96-well plate with standards, samples and tabs for names,
dates, dilutions and absorbance

Set the plate (96 or 384 wells), the standard series (top concentration,
dilution step, levels, series), the number of samples and their
replicates, and the number of quality control (QC) levels. The layout is
built from these parameters and can be edited on the plate: select wells
and choose their type.

The standard series stand side by side. Series longer than a column (or
a row) go on together in the next ones. Samples placed after the
standard start right after the blank of the first series and take the
free wells in the filling direction, column-wise or row-wise, so every
level added to the standard moves them.

The standard is set in one of two ways:

- **Dilution series**: the concentrations are calculated from the top
  concentration, the dilution step and the number of levels.
- **Set values**: type the concentrations separated by spaces or commas,
  with a point as the decimal mark (`50, 20, 7.5, 2.5`). The first value
  is `S1`; the order is kept. At least 3 different positive values are
  needed. The table and the layout follow the typing; until the text can
  be read, they show the last valid values.

In both, **Standard series** is the number of times the standard is
repeated on the plate.

Changing the parameters of the plate, the standards or the sample
replicates discards the edits of the layout.

### Fill in the plate in the app

The other sub-tabs hold the values of the wells:

- **Sample names**, **Dates**, **Dilutions**: type the values or paste a
  column from Excel, select wells and click a value. **Place the list**
  puts the whole list on the samples in the order of filling, **In
  order** or **In a cycle** (for example, the dilutions 1, 2, 4, 8 for
  each sample). A dilution is a factor: `10` or `1:10`.
- **Row by row**, the table under the plate map, shows one row per
  sample. `Enter` and the arrows move between the fields, and a column
  copied from Excel fills this field and those after it.
- **+ Layer** adds a column of your own, such as a lot or a preparation.
  It is part of the identity of a sample: wells with different values
  are not replicates of each other.
- **OD**: paste the grid from the plate reader, with or without the row
  letters and column numbers, and click **Pass to Data import**. The
  plate is analysed without a file.

A value is given to all replicates of the sample unless this option is
unticked. The names, dates, dilutions and layers follow their samples
when the layout is edited or shifted. The OD belong to the wells of the
plate and never move.

The template is kept only while the page is open: reloading the page or
changing the language starts a new one.

### Or fill in a file

**Download Template** saves an Excel file in one of two formats. What
was given in the app is already filled in, and the cells still to be
filled are marked `X`.

| Format | Content |
|----|----|
| **Plate maps** (a sheet per column) | a plate grid on each sheet: `type`, `conc`, `sample.name`, `sample.date`, `dilution`, `OD`; a new sheet with a grid adds a column to the data |
| **Long table** (a row per well) | one row per used well with the same columns |

## 2. Data import

Choose the **type of analysis**, which sets the acceptance criteria, and
enter the **analyte** (for example, `IL-6`). Both are required before a
file can be loaded.

| Type of analysis | Criteria |
|----|----|
| **LBA (ICH M10)** | ICH M10 limits for ligand binding assays |
| **Colorimetric assay** | tighter limits for BCA, Griess and similar assays |
| **Custom** | the criteria of your method, edited on their own tab |

Then choose the file. The format is recognised automatically, and every
problem is listed with the well or row where it occurs. Errors stop the
analysis; warnings do not.

**Import analysis** opens a run saved on the Report step with its data,
settings, exclusions, report fields and comments. The data file is not
needed. If this version of the app gives results that differ from the
saved ones by more than 0.1 %, a warning says which.

### File formats

**Table** (`.xlsx`, `.csv`): one row per well. Only `type` and `OD` are
required.

| Column | Content |
|----|----|
| `type` | `standard`, `sample`, `QC`, or the role of a background or control well (below) |
| `OD` | optical density |
| `conc` | concentration of the standards, nominal concentration of the QC |
| `dilution` | dilution factor, 1 by default |
| `id`, `sample.name`, `sample.date`, `well` | optional |
| any other | additional columns of the samples |

**Plate workbook** (`.xlsx`): the sheets `Layout` (well codes on the
plate grid), `OD` (the same grid), `Standards` (`level`, `conc`),
`Samples` (`id`, `name`, `dilution` and additional columns) and,
optionally, `QC` (`id`, `conc`). The sheet names may be in English or
Russian. Wells with the same code are replicates.

**Background and control wells:**

| Plate code | `type` in a table | Well |
|----|----|----|
| `B` | `wash buffer blank` or `blank` | wash-buffer (reagent) blank |
| `CB` | `chromogen blank` | chromogen blank |
| `BS` | `blank sample` | matrix without the analyte |
| `Z` | `zero` | zero calibrator |
| `NCC-W`, `NCC-X3`, `NCC-S3` | `no-capture wash`, `no-capture sample`, `no-capture calibrator` | no-capture controls with wash buffer, sample `X3` or calibrator `S3`; they are not background |
| `NC` | `NC` | negative control in files of earlier versions |

**CSV files** are either comma-separated with a decimal point or
semicolon-separated with a decimal comma.

## 3. Standard curve

![Standard curve and weighted residuals for the synthetic IL-6 ELISA,
with the excluded wells marked by red
crosses](../reference/figures/standard-curve.png)

Standard curve and weighted residuals for the synthetic IL-6 ELISA, with
the excluded wells marked by red crosses

- **Background** shows the wells subtracted, their mean and SD, and
  every background well next to the calibrators. Choose the role to
  subtract on the left. Click a well to exclude it with a reason.
- **Standard curve and residuals** shows the fit and the comparison of
  all six models. Choose the model and the weighting on the left, or
  click a row of the comparison.
- **Model parameters** shows the verdict of the run, the coefficients
  and the back-calculated standards.

Choose the **X units** here as well: figures, tables and reports are
exported only with the units of the calibrators.

### Exclude a standard point

Click a point on the curve or on the residuals and give a reason. The
point becomes a red cross and the model is refitted; click the cross to
restore it.

The curve on all standards stays on the plot as a dashed line. The tab
**Original vs refitted** compares the coefficients, the back-calculated
standards and the number of accepted levels of both fits. The refitted
model is used for the results, and the exclusions with their reasons go
to the report.

### A quadratic curve that turns

If a quadratic curve turns within the standards, one OD matches two
concentrations. The app then calculates no concentrations. Choose
another model, or tick **Set a monotonic interval** and enter bounds on
one side of the turning point.

## 4. Results

The table has one row per sample well. The quality controls are on their
own sub-tab, with the nominal and the measured concentration and the
recovery.

| Column | Meaning |
|----|----|
| `OD`, `OD.net` | OD as measured and after the background subtraction |
| `DF` | dilution factor |
| `C` | concentration within the accepted range, multiplied by the dilution factor; the only column used for the sample result |
| `C.low`, `C.up` | 95 % confidence interval |
| `RS` | range status: `OK`, `Below`, `Above`, `OD <= blank`, `No solution`, `Missing OD`, `Background unavailable` or `Range not accepted` |
| `VS` | value source: `Interp` (interpolated), `Extrap` (extrapolated), `Subst` (substituted) or `None` |
| `Inc` | whether the well is included in the sample result |

A dash in `C.low` and `C.up` means that the interval is wider than the
range of the standards, so it does not locate the concentration.

**Rounding** changes only what is shown: the cells of the exported
workbook keep full precision.

### Samples outside the curve

By default, samples outside the quantification range get no
concentration. The **Exploration mode** (**Outside the curve** on the
left) adds the column `C.est` with every value of the well:

- extrapolated above the highest or below the lowest calibrator;
- **assigned to non-detects**: a fixed value, or a value from the limit
  of detection (LOD).

These values keep their range status, are marked in `VS` and never enter
the sample result. See
[Methods](https://ilya-v-smirnov.github.io/Linearity-App/articles/methods.html#non-detects)
for the LOD and the substitution.

## 5. Result Summary

![Quality summary with quantification status, replicate CV, dilution
linearity and quality control
metrics](../reference/figures/quality-summary.png)

Quality summary with quantification status, replicate CV, dilution
linearity and quality control metrics

- **Samples (C)**: the mean, SD and CV of the technical replicates, and
  the agreement between the dilutions of each sample.
- **Exploratory values (C.est)**: the same for the values of the
  exploration mode, when it is on.
- **Quality controls**: the bias of each QC well and level.
- **Infographics**: summary tiles and figures of all of these.

Replicates are wells of one sample at one dilution: the same code, name,
date and additional columns. With one usable well the precision is not
assessable; whether the value is then reported or withheld is a
criterion of the method.

A part of the assessment that the design does not allow, such as
dilution linearity when every sample is measured at one dilution, is
named as such.

## 6. Report

Enter the experiment title, the date, the operator and the plate, and
choose a **short** or a **detailed** report.

| Button | File |
|----|----|
| **Download report (Word)**, **Download report (PDF)** | the report, with the same content in both formats ([example of a short report](https://github.com/ilya-v-smirnov/Linearity-App/blob/main/docs/example-report.pdf)) |
| **Download all tables (Excel)** | every table of the app in one workbook, each on its own sheet |
| **Download analysis** | the data, settings, exclusions, report fields and comments as one `.json` file |

The sub-tab **Comments** holds notes on the run; they can be included in
the report.

**Download analysis** is available as soon as data are loaded. The other
exports also need the units, the analyte and a usable background. The
operator and the comments are stored in the file as plain text.

## Use from R

The calculation does not need the app.

``` r

library(LinearityApp)
path <- system.file("extdata", "bca_plate.xlsx", package = "LinearityApp")
data <- check_assay(read_assay(path))
res <- calculate(data, model = "4PL", weights = "1/y2", explore = FALSE)
head(res$result[, c("well", "sample.name", "dilution", "OD", "conc", "flag")])
#>   well sample.name dilution     OD     conc flag
#> 1   A3          T1        5 0.2230 2.062508   OK
#> 2   A4          T1        5 0.2322 2.212338   OK
#> 3   A5          T1        5 0.2353 2.263199   OK
#> 4   B3          T2        5 0.1780 1.356377   OK
#> 5   B4          T2        5 0.1854 1.469145   OK
#> 6   B5          T2        5 0.1850 1.463013   OK
res$quality$accepted
#> [1] TRUE
message_text(res$notes, "en")
#> [1] "Some parameters of the 4PL model are not determined by the standards (e.g. the upper asymptote is not reached): the curve and the concentrations are valid, but the confidence intervals of the parameters are not reliable."
```

`res$qc` holds the quality controls, `res$quality` the assessment of the
standards, samples and dilutions.
[`assess_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_samples.md)
assesses the samples with another grouping.

## Example files

They are installed with the package in
`system.file("extdata", package = "LinearityApp")`.

| File | Assay |
|----|----|
| `bca_plate.xlsx` | BCA, plate workbook (the measurements of `bca_semicolon.csv`) |
| `bca_semicolon.csv` | BCA, protein concentration |
| `elisa_smicb_comma.csv` | sandwich ELISA, soluble MICB in plasma, ng/ml ([Stolbovaya et al., 2025](https://doi.org/10.1111/tan.70039)) |
| `griess.xlsx` | Griess assay, nitrite production by immune cells |
| `invalid/*.xlsx` | files with typical input errors |

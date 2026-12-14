# Changelog

## LinearityApp 0.5.0

The first tagged release. The app and the package go from the layout of
a plate to a report.

### Plate and data

- Plate templates for 96 and 384 wells, filled in the app or in Excel,
  with names, dates, dilutions and own columns.
- Import of plate workbooks and tables (`.xlsx`, `.csv`); the check
  names the wells and the cause of each problem.
- Background subtraction with a choice of the blanks.

### Calibration

- Six models: linear, quadratic, log–log linear, log–log quadratic, 4PL
  and 5PL, with weighting and a comparison of models.
- Standards are excluded only with a reason; the original and the
  refitted curve are compared.
- Concentrations with 95 % confidence intervals, which include the
  uncertainty of the curve.
- Samples outside the quantification range are flagged and not
  extrapolated by default.

### Quality and reports

- Acceptance criteria for ligand binding assays (based on ICH M10), for
  colorimetric assays, or set by the user.
- Checks of calibrators, quality controls, replicate precision and
  dilution linearity.
- Short and detailed reports in Word and PDF, all tables in Excel.
- A run is saved to a file and reopened with its data, settings and
  exclusions.

### Validation

- The 4PL and 5PL fits and the back-calculated concentrations are
  compared with `drc` and [`nls()`](https://rdrr.io/r/stats/nls.html),
  and the coverage of the confidence intervals is checked by simulation:
  see the [validation
  page](https://ilya-v-smirnov.github.io/Linearity-App/articles/validation.html).

### Examples

- Two runs open from the menu of the app: a synthetic IL-6 ELISA and an
  ELISA of soluble MICB in plasma, with real data of a [published
  study](https://doi.org/10.1111/tan.70039).

The interface and the reports are in English and Russian.

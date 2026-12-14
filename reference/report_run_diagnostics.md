# Status and QC Counts for the Diagnostic Page

The status of the run is the decision of
[`assess_run()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_run.md):
a run without quality controls in its design is accepted on its
calibration. The quality controls are `"not_planned"` without QC wells
in the data, `"not_assessed"` when they were planned but the background
or the calibration gives no basis for them, else `"passed"` or
`"failed"`.

## Usage

``` r
report_run_diagnostics(
  result,
  profile = "none",
  assessment = result$quality,
  lang = "en"
)
```

## Arguments

- result:

  Output of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- profile:

  Type of analysis (see
  [`analysis_types()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_types.md)).

- assessment:

  The assessment of the samples of the result summary (see
  [`assess_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_samples.md)).

- lang:

  Language code.

## Value

A list for
[`report_diagnostic_rows()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_diagnostic_rows.md).

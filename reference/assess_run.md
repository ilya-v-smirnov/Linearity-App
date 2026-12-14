# Quality Assessment of a Run

Combines the calibration acceptance, the QC rule, replicate precision,
dilution linearity and the quality of the curve into a verdict.

## Usage

``` r
assess_run(
  fit,
  standards,
  calibration,
  result,
  qc,
  range,
  lack_of_fit,
  criteria = qc_criteria(),
  background = "ok"
)
```

## Arguments

- fit:

  A `lin_fit` object.

- standards, calibration:

  Outputs of
  [`assess_standards()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_standards.md)
  and
  [`calibration_acceptance()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calibration_acceptance.md).

- result, qc:

  Well-level sample and QC results.

- range:

  Quantification range.

- lack_of_fit:

  Output of
  [`lack_of_fit()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/lack_of_fit.md).

- criteria:

  See
  [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md).

- background:

  Status of the background (see
  [`background_summary()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_summary.md)):
  `"unavailable"` suspends the verdict, the only reason given is then
  the missing background (the other criteria are assessed on the OD as
  measured and would mislead).

## Value

A list with `standards`, `calibration`, `samples`, `sets`, `dilution`,
`dilution_na` (see
[`assess_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_samples.md)),
`qc`, `curve` (R2, residual SE, lack-of-fit p), `accepted` (logical),
`background` (the status) and `reasons` (list of `lin_message`
explaining a rejection or warnings).

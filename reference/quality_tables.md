# Quality Tables for Display

Formats the parts of a quality assessment (see
[`assess_run()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_run.md))
as tables with translated column names, for the app and the report.

## Usage

``` r
quality_tables(
  quality,
  lang = "en",
  highlight = FALSE,
  rounding = NULL,
  hide = NULL
)
```

## Arguments

- quality:

  The `quality` element of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md),
  or a list with the same elements (e.g. `samples`, `sets`, `dilution`
  and `dilution_na` from
  [`assess_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_samples.md)
  or
  [`assess_estimates()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_estimates.md));
  without `sets` the dilutions measured are read from `samples`.

- lang:

  Language code.

- highlight:

  If `TRUE`, the values failing the acceptance criteria are wrapped in
  `<span class="crit-fail">` and the texts from the data are escaped,
  for tables rendered as HTML: the bias, CV and verdict of the
  standards, the CV and precision of the technical replicates, the
  deviation from the mean, the CV between dilutions and the verdict of
  the dilutions (limits from `quality$criteria`, by default those of
  [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md)).

- rounding:

  Rounding of the concentrations of the samples and the dilutions: a
  list with `fun` and `par` (see
  [`mod_rounding_server()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/mod_rounding.md));
  `NULL` for three significant digits.

- hide:

  Identification columns left out of the tables of the samples and the
  dilutions (see
  [`hideable_columns()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/hideable_columns.md));
  the samples are still told apart by them.

## Value

A named list of data.frames (`standards`, `wells`, `wells_deviating`,
`qc`, `samples`, `dilution`, `dilution_detail`, `curve`); absent parts
are `NULL`. `dilution` has one row per sample (the dilutions measured,
as a range with their number, and the number compared, the mean over
them, the CV between them and the verdict with the criterion failed) and
`dilution_detail` one row per sample and dilution (the mean of the
replicates, the mean over the dilutions and the deviation from it). The
standards are sorted by decreasing concentration. `wells` has the wells
of every standard level against the plan (planned, fitted,
back-calculated and the lost wells with their reasons) and
`wells_deviating` only its levels with fewer back-calculated wells than
planned; both are `NULL` when no level deviates from the plan.

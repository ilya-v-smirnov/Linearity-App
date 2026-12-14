# Tables of a Sample Assessment

Every technical replicate set is shown: a set without a value (no well
within the accepted range for the sample result, no value from the curve
for the exploratory values) says why in its precision, so that a sample
measured without a result is not mistaken for a sample not measured.
Every sample measured at two or more dilutions is listed among the
dilutions: one whose dilutions cannot be compared says why (no value at
any dilution, or fewer than two with a value), and the dilutions not
compared are listed in the details with the reason (see
[`dilution_detail_rows()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/dilution_detail_rows.md)).
The assessment itself is not changed.

## Usage

``` r
sample_tables(
  assessment,
  criteria,
  lang = "en",
  highlight = FALSE,
  rounding = NULL,
  hide = NULL
)
```

## Arguments

- assessment:

  Output of
  [`assess_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_samples.md)
  or
  [`assess_estimates()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_estimates.md).

- criteria:

  See
  [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md).

- lang:

  Language code.

- highlight, rounding, hide:

  See
  [`quality_tables()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/quality_tables.md).

## Value

A list with `replicates` (one row per set), `dilution` (one row per
sample; `NULL` when no sample is measured at two or more dilutions) and
`dilution_detail` (one row per sample and dilution, see
[`quality_tables()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/quality_tables.md));
`NULL` without an assessment.

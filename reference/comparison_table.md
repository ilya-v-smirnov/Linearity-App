# Comparison of Models for Display

While all fitted models use the same wells the table is compact and
marks the model with the lowest AIC. A column with the number of
standards without a back-calculated concentration appears when a model
has some (the errors are those of the back-calculated standards).
Otherwise it gets a column with the wells used (`15/16`: wells in the
fit / wells of the common set) instead of the mark, and the attribute
`note` explains the difference (see
[`comparison_note()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/comparison_note.md)).
When a model cannot be fitted, a last column says why (see
[`comparison_status()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/comparison_status.md)).

## Usage

``` r
comparison_table(cmp, lang, acceptance = NULL)
```

## Arguments

- cmp:

  Output of
  [`compare_models()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/compare_models.md).

- lang:

  Language code.

- acceptance:

  Optional output of
  [`model_acceptance()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/model_acceptance.md).

## Value

A data.frame with translated column names and rounded values.

## Details

With `acceptance`, a last column gives the standard levels passed by
each model and the decision on its calibration (see
[`model_acceptance()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/model_acceptance.md)).

# Agreement Between Dilutions for Each Well

Agreement Between Dilutions for Each Well

## Usage

``` r
well_linearity(
  result,
  dilution = NULL,
  dilution_na = NULL,
  key_cols = character(0)
)
```

## Arguments

- result:

  Well-level sample results.

- dilution:

  Output of
  [`dilution_linearity()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/dilution_linearity.md),
  or `NULL`.

- dilution_na:

  Output of
  [`dilution_not_assessable()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/dilution_not_assessable.md),
  or `NULL`.

- key_cols:

  Columns identifying a sample (see
  [`sample_key_columns()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/replicate_keys.md)).

## Value

A data.frame, one row per well of `result`: `status` of its sample
(`"linear"`, `"nonlinear"`, `"not_assessable"`, or `NA` for a sample at
one dilution) and `cv` (% between the dilutions of the sample).

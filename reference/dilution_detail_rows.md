# Dilutions of the Samples Compared, Row by Row

The rows of
[`dilution_linearity()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/dilution_linearity.md),
then, for the same samples and those of
[`dilution_not_assessable()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/dilution_not_assessable.md),
the dilutions measured but not compared: those without a value and, for
a sample with a single dilution with values, that dilution too. Without
them a dilution measured below the range could not be told from a
dilution not measured.

## Usage

``` r
dilution_detail_rows(dilution, dilution_na, samples, key_cols)
```

## Arguments

- dilution:

  Output of
  [`dilution_linearity()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/dilution_linearity.md),
  or `NULL`.

- dilution_na:

  Output of
  [`dilution_not_assessable()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/dilution_not_assessable.md),
  or `NULL`.

- samples:

  Technical replicate sets, one per sample and dilution (`sets` of
  [`assess_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_samples.md)),
  or `NULL` for the rows of `dilution` only.

- key_cols:

  Columns identifying a sample.

## Value

A data.frame with the `key_cols`, `dilution`, `n`, `n.quantified`,
`mean`, `overall`, `deviation` (`NA` for the dilutions not compared),
`flag` (the flags of the sets at a dilution not compared) and
`compared`; the samples in the order of `dilution`, then of
`dilution_na`, each by increasing dilution. `NULL` for no row.

# Samples Whose Dilutions Cannot Be Compared

Samples measured at two or more dilutions of which fewer than two have
wells used in the result.

## Usage

``` r
dilution_not_assessable(samples, dilution, key_cols)
```

## Arguments

- samples:

  Technical replicate sets (see
  [`summarise_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/summarise_samples.md)).

- dilution:

  Output of
  [`dilution_linearity()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/dilution_linearity.md),
  or `NULL`.

- key_cols:

  Columns identifying a sample.

## Value

A data.frame with the `key_cols`, or `NULL` for none.

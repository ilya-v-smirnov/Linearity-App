# Dilution Linearity

For each sample measured at two or more dilutions, compares the
dilution-corrected mean concentration at each dilution with the mean
over all dilutions and computes the CV across dilutions.

## Usage

``` r
dilution_linearity(samples, criteria = qc_criteria(), key_cols = NULL)
```

## Arguments

- samples:

  Output of
  [`summarise_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/summarise_samples.md)
  with a `dilution` column.

- criteria:

  See
  [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md).

- key_cols:

  Columns identifying a sample; by default `sample.name` and
  `sample.date`.

## Value

A data.frame with the `key_cols`, `dilution`, `n` and `n.quantified`
(wells of the sample at the dilution, summed over the rows of
`samples`), `mean` (at the dilution), `overall` (the mean over the
dilutions of the sample), `deviation` (% of `mean` from `overall`), `cv`
(% across dilutions) and `pass`; `NULL` if no sample has several
dilutions.

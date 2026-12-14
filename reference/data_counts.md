# Summary Counts of Imported Data

Summary Counts of Imported Data

## Usage

``` r
data_counts(data)
```

## Arguments

- data:

  Validated data.

## Value

A named integer vector: `wells`, `levels`, `series`, `samples` (distinct
combinations of
[`sample_columns()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/sample_columns.md)
among the samples), `qc` (distinct QC codes, or nominal concentrations
without codes) and `blanks`.

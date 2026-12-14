# Collect the State of the Steps

Collect the State of the Steps

## Usage

``` r
collect_analysis(parts)
```

## Arguments

- parts:

  A list of functions (reactives), each returning a named list of
  sections of the analysis (see
  [analysis_file](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_file.md));
  the sections of the same name are joined.

## Value

The state of the run for
[`write_analysis()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_file.md),
without `check`.

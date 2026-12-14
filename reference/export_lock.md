# Why Exports Are Locked

Why Exports Are Locked

## Usage

``` r
export_lock(units_ok, background = NULL, analyte_ok = TRUE)
```

## Arguments

- units_ok:

  Whether the units of the calibrator are chosen (see
  [`units_chosen()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/units_chosen.md)).

- background:

  Status of the background (see
  [`background_summary()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_summary.md)),
  or `NULL` when it is not known.

- analyte_ok:

  Whether the analyte is given on the Data import step.

## Value

`NULL` when the exports are ready, otherwise `"analyte"`, `"units"` or
`"background"`, in the order of the steps.

# Display Formats of the Result Tables

The tables keep the values at full precision; only what they show is
rounded: the optical densities to
[`od_digits()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/od_digits.md)
significant digits, the concentrations as chosen by the user, the
recoveries to the decimals of
[`recovery_digits()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/recovery_digits.md).
The interactive tables apply the formats when they display a cell (see
[`results_datatable()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/results_datatable.md)),
the workbooks as the number format of each cell (see
[`excel_formats()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/excel_formats.md)),
so that sorting, filtering and a later import work on the exact values.

## Usage

``` r
value_formats(table, round_fun = signif, round_par = 3)
```

## Arguments

- table:

  Result or QC table with the full column names (see
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md));
  the decimals of the recoveries in column `.digits` when they depend on
  the limits (see
  [`recovery_digits()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/recovery_digits.md)).

- round_fun, round_par:

  Rounding of the concentrations chosen by the user (see
  [mod_rounding](https://ilya-v-smirnov.github.io/Linearity-App/reference/mod_rounding.md)).

## Value

A list named by column: `fun` (`"signif"` or `"round"`) and `digits`
(one value, or one per row).

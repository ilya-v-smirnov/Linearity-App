# Tables of the Wells in the Report

Without the exploration mode the wells give one table. In it (a column
`conc.est`) they give two, which a page holds: the sample result (the
measurement, `C` and the inclusion) and the exploratory values (`C.est`,
its interval and the value source); both keep the identification of the
wells, the dilution and the range status.

## Usage

``` r
report_result_tables(wells)
```

## Arguments

- wells:

  Well-level results with the column names of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

## Value

A list with `result` and `estimates` (`NULL` without the exploration
mode), their columns in display order (see
[`result_columns()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/result_columns.md)).

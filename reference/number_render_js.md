# Display of the Numbers of an Interactive Table

Display of the Numbers of an Interactive Table

## Usage

``` r
number_render_js(fun, digits = NULL, column = NULL)
```

## Arguments

- fun:

  `"signif"` or `"round"` (see
  [`value_formats()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/value_formats.md)).

- digits:

  Significant digits or decimals of the whole column, or `NULL` with
  `column`.

- column:

  Index (0-based) of a hidden column with the digits of each row.

## Value

A JavaScript render function: the cell shown rounded, as in the
workbooks (see
[`excel_formats()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/excel_formats.md)),
with its value kept for sorting and filtering.

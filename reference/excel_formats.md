# Number Formats of the Cells of a Workbook

The number format of each cell shows the value rounded while the cell
keeps it at full precision (see
[`value_formats()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/value_formats.md)).
Excel has no format of significant digits: each cell gets the decimals
that show them
([`signif_decimals()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/signif_decimals.md));
values below 1e-4 or from 1e5 in absolute value are shown in e-notation,
as in the interactive tables. Excel cannot show fewer digits than the
integer part has: a number with more integer digits than the significant
digits, or rounded to tens or more, is shown as an integer.

## Usage

``` r
excel_formats(x, fun, digits)
```

## Arguments

- x:

  Numeric vector.

- fun:

  `"signif"` or `"round"`.

- digits:

  Significant digits or decimals: one value, or one per value.

## Value

Character vector of Excel number formats; `NA` for missing values.

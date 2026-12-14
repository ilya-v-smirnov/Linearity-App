# Number Formats of a Table in a Workbook

The cells keep the values at full precision and show them with the
number formats of
[`excel_formats()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/excel_formats.md).

## Usage

``` r
add_number_formats(wb, sheet, table, formats)
```

## Arguments

- wb:

  A workbook.

- sheet:

  Name of the sheet.

- table:

  The table written from the first row (header) of the sheet.

- formats:

  Formats of the columns (see
  [`value_formats()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/value_formats.md)).

## Value

Called for its side effect on `wb`.

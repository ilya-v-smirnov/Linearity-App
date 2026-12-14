# A Sheet of the Workbook of All Tables

A Sheet of the Workbook of All Tables

## Usage

``` r
table_sheet(name, data, filter = FALSE, formats = NULL, absent = NULL)
```

## Arguments

- name:

  Name of the table in the app, the name of the sheet.

- data:

  A data.frame, or `NULL` when the table is expected by the design but
  has no result (see `absent`).

- filter:

  Whether the sheet gets the filters of Excel and a frozen header (the
  results and their analysis).

- formats:

  Number formats of the columns (see
  [`value_formats()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/value_formats.md)),
  or `NULL`.

- absent:

  Why a table expected by the design has no result: written on the sheet
  in place of the table.

## Value

A list, or `NULL` when there is neither a table nor a reason.

# Write Result Tables to a Workbook

Each table on a sheet of its own; the cells keep the values at full
precision and show them with the number formats of
[`excel_formats()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/excel_formats.md).

## Usage

``` r
write_result_xlsx(sheets, formats, file)
```

## Arguments

- sheets:

  Named list of data.frames.

- formats:

  List of the formats of each sheet (see
  [`value_formats()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/value_formats.md)),
  named by sheet and, within, by the column names of the table; sheets
  without formats are written as they are.

- file:

  Path of the workbook.

## Value

`file`, invisibly.

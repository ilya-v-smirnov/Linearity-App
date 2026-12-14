# Write All the Tables to a Workbook

One table on each sheet, named as in the app (see
[`excel_sheet_names()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/excel_sheet_names.md)),
the header in bold. The sheets of the results and of their analysis get
the filters of Excel and a frozen header; a table expected by the design
without a result says why on its sheet.

## Usage

``` r
write_tables_xlsx(sheets, file, lang = "en")
```

## Arguments

- sheets:

  List of sheets (see
  [`table_sheet()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/table_sheet.md));
  `NULL` elements are left out.

- file:

  Path of the workbook.

- lang:

  Language code (the name of an empty workbook).

## Value

`file`, invisibly.

# Compact Codes of the Report Tables

The range status (`RS`), the value source (`VS`) and the inclusion
(`Inc`) of the tables of results, shortened for the width of a page; in
the precision of the replicates and the verdict on the dilutions, "No
result" becomes a dash with the range status of the wells in RS codes
(`"\u2013 (NS; A)"`) and "Not assessable" `"n/a"`. The confidence limits
of a value from the curve left without an interval (see
[`wide_interval()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/wide_interval.md))
are a dash as well. The codes are the same in every language; the legend
explains them.

## Usage

``` r
report_code_map()

report_codes(table, lang = "en")
```

## Arguments

- table:

  A table of results with the short column names (see
  [`abbreviate_columns()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/abbreviate_columns.md))
  and the translated values (see
  [`localize_result()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/localize_result.md)),
  or `NULL`.

- lang:

  Language code.

## Value

`report_code_map()`: for each column, a named character vector: the code
of each key. `report_codes()`: a list with `data` (the table with the
codes) and `used` (for each column, the keys of the codes in the table)
and `columns` (the column names of the table).

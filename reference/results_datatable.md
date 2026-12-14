# Interactive Result Table

Wells are sorted in the order of the plate rather than alphabetically,
and flags are coloured like the infographic of the flags above the
table. The table keeps the numbers at full precision, so that sorting
and filtering work on the exact values; the cells show them rounded (see
[`value_formats()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/value_formats.md)):
`0.0000541` with three significant digits reads `5.41e-5`.

## Usage

``` r
results_datatable(table, lang, page_length = 25, formats = NULL)
```

## Arguments

- table:

  Result table (see
  [`order_result()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/order_result.md))
  with translated flags.

- lang:

  Language code.

- page_length:

  Rows per page.

- formats:

  Display formats named by the column names of `table` (see
  [`value_formats()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/value_formats.md));
  `NULL` shows the values as they are.

## Value

A DT widget.

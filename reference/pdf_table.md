# A Table of the PDF Report

The table of the Word report (see
[`report_flextable()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_flextable.md))
with widths that fit the text (see
[`pdf_column_widths()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/pdf_column_widths.md);
a table whose longest words do not fit is set in 9 or 8 pt), drawn once;
it is split between pages by rows, the header repeated on each part (see
[`pdf_table_rows()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/pdf_table_rows.md);
a table with merged cells is drawn again for each part). The marks of
acceptance are drawn in the font of symbols.

## Usage

``` r
pdf_table(block, width, fonts)
```

## Arguments

- block:

  A `table` block (see
  [`report_blocks()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_blocks.md)).

- width:

  Width of the text, in inches.

- fonts:

  Fonts (see
  [`pdf_fonts()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/pdf_fonts.md)).

## Value

A list with `make` (a function of the first and the last row giving the
piece of these rows), `header` (height of the header), `rows` (heights
of the rows) and `just`.

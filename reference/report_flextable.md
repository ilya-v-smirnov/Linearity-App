# A Report Table for Word

Aptos Narrow; the header in bold; thin lines above and under the header
and under the last row; alternate rows of values on a light grey
background; numbers aligned to the right. The header is repeated on each
page, and a row is not split between pages. With `merge`, the equal
cells of these columns are merged and each group is closed by a line,
without the shading.

## Usage

``` r
report_flextable(data, merge = NULL, width = 0, font = "Aptos Narrow")
```

## Arguments

- data:

  A data.frame.

- merge:

  Indices of the columns whose equal cells are merged, or `NULL`.

- width:

  Preferred fraction of the text width; zero uses the default.

- font:

  Font family of the table (the PDF report uses one installed, see
  [`pdf_fonts()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/pdf_fonts.md)).

## Value

A flextable.

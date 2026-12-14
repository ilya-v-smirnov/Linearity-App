# Write the Report to PDF

The blocks of the Word report (see
[`report_blocks()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_blocks.md))
drawn on A4 pages with the margins of the Word report: the tables as in
Word (see
[`report_flextable()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_flextable.md)),
split between pages by rows with the header repeated; the operator and
the plate in the page header, the page and the number of pages in the
footer. The fonts are those installed (see
[`pdf_fonts()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/pdf_fonts.md)).

## Usage

``` r
write_report_pdf(blocks, file, plot)
```

## Arguments

- blocks:

  Output of
  [`report_blocks()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_blocks.md).

- file:

  Output `.pdf` path.

- plot:

  Plot from
  [`get_plots()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/get_plots.md)
  for the `plot` block.

## Value

The path, invisibly.

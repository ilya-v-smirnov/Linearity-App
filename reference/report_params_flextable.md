# Parameters of a Report Section for Word

The labels in one column and the values, in bold, in the other: a table
without lines, so that the values are aligned under each other and a
long value wraps within its column.

## Usage

``` r
report_params_flextable(items, status = FALSE, font = "Aptos")
```

## Arguments

- items:

  The `items` of a `params` block (see
  [`report_blocks()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_blocks.md)).

- status:

  Whether the block is the table of the run diagnostics.

- font:

  Font family (the PDF report uses one installed, see
  [`pdf_fonts()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/pdf_fonts.md)).

## Value

A flextable.

## Details

With `status` (the run diagnostics of the first page) the labels are in
bold and the values plain, with the status word that begins a value
coloured (see
[`report_status_parts()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_status_parts.md)).

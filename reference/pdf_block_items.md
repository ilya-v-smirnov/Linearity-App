# Pieces of a Report Block in the PDF

Pieces of a Report Block in the PDF

## Usage

``` r
pdf_block_items(block, page, fonts, plot)
```

## Arguments

- block:

  A block of
  [`report_blocks()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_blocks.md).

- page:

  Page layout (see
  [`pdf_page()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/pdf_page.md)).

- fonts:

  Fonts (see
  [`pdf_fonts()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/pdf_fonts.md)).

- plot:

  Plot for the `plot` block.

## Value

A list of items: `piece` (a piece of
[`pdf_paragraph()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/pdf_paragraph.md)),
`table` (see
[`pdf_table()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/pdf_table.md)),
`plot` (with `plot`, `width`, `height`) or
[`break`](https://rdrr.io/r/base/Control.html); each with `keep` when it
stays with the next item.

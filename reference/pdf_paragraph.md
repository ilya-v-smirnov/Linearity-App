# A Paragraph of the PDF Report

Runs of text set word by word in lines as wide as the text (a line
breaks at a space, or at a line break of the text), each line aligned;
the marks of acceptance in the font of symbols. Measured on the open
device.

## Usage

``` r
pdf_paragraph(runs, width, align = "left", top = 0, bottom = 2, symbol = NULL)
```

## Arguments

- runs:

  List of runs, each a list with `text` and `props` (an
  [`officer::fp_text()`](https://davidgohel.github.io/officer/reference/fp_text.html)).

- width:

  Width of the text, in inches.

- align:

  `"left"`, `"center"` or `"right"`.

- top, bottom:

  Space above and under the text, in points.

- symbol:

  Font family of the marks (see
  [`pdf_fonts()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/pdf_fonts.md)).

## Value

A piece: a list with `grob`, `width`, `height` and `just`.

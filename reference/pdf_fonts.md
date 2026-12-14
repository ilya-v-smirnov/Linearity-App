# Fonts of the PDF Report

The Word report names Aptos and Aptos Narrow, which Word supplies; a PDF
is drawn with fonts installed on the computer, so the first family found
of each list is used (the same metrics measure and draw the text). The
marks of acceptance (see
[`pdf_symbols()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/pdf_symbols.md)),
missing from most text fonts, are drawn with a font that has them.

## Usage

``` r
pdf_fonts()
```

## Value

A list with `text` (the text and the parameters), `table` (the tables, a
narrow family when there is one) and `symbol` (the marks).

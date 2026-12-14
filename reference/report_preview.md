# Preview of the Report

An HTML page with the blocks of the report; long tables are cut.

## Usage

``` r
report_preview(blocks, plot_output, lang = "en", max_rows = 8)
```

## Arguments

- blocks:

  Output of
  [`report_blocks()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_blocks.md).

- plot_output:

  UI of the plot, or a function taking its report block and returning
  the UI.

- lang:

  Language code.

- max_rows:

  Rows of a table shown in the preview.

## Value

A shiny tag.

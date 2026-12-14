# Write the Report to Word

An A4 page with margins of 2 cm (top), 2.5 cm (bottom) and 1.5 cm (left
and right); the text in Aptos, the tables in Aptos Narrow (see
[`report_flextable()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_flextable.md));
the operator and the plate in the page header.

## Usage

``` r
write_report(blocks, file, plot)
```

## Arguments

- blocks:

  Output of
  [`report_blocks()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_blocks.md).

- file:

  Output `.docx` path.

- plot:

  Plot from
  [`get_plots()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/get_plots.md)
  for the `plot` block.

## Value

The path, invisibly.

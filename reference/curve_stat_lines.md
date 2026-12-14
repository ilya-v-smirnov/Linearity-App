# Statistics of the Standard Curve in the Report

The statistics shown under the plots of the standard curve step (see
[`r2_ui()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/r2_ui.md),
[`mean_error_ui()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/mean_error_ui.md),
[`lof_ui()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/lof_ui.md)),
as lines of the parameters of the calibration: R2, the mean absolute
error of the back-calculated wells and the lack-of-fit test with its
verdict, or why it is unavailable. A statistic that cannot be computed
is shown as a dash.

## Usage

``` r
curve_stat_lines(result, lang = "en", compact = FALSE)
```

## Arguments

- result:

  Output of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- lang:

  Language code.

- compact:

  Use the p-value without commentary, or a dash, for a one-line summary.

## Value

A list of `line` blocks (see
[`report_blocks()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_blocks.md)).

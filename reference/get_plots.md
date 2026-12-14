# Standard Curve and Residual Plots

Standard Curve and Residual Plots

## Usage

``` r
get_plots(
  result,
  xtitle = "",
  ytitle = "",
  plot.theme = NULL,
  lang = "en",
  show_original = TRUE
)
```

## Arguments

- result:

  Output of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- xtitle, ytitle:

  Axis titles of the standard curve.

- plot.theme:

  Optional ggplot2 theme added to both plots.

- lang:

  Language of the residual plot titles and the legend.

- show_original:

  Show the curve fitted on all standards as a dashed line (see
  [`plot_standard_curve()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/plot_standard_curve.md)).

## Value

A cowplot grid.

# Plot Standard Curve with Fitted Model

Standards used in the fit are shown as points, standards excluded by the
user as red crosses; the bounds of a monotonic interval set for a
quadratic curve as dotted lines. The concentration axis is logarithmic
except for the polynomial models on the original scale; the OD axis is
logarithmic for models fitted on log10 scales. With excluded points, the
curve fitted on all standards can be shown as a dashed line next to the
refitted curve.

## Usage

``` r
plot_standard_curve(
  result,
  xtitle = "",
  ytitle = "",
  show_original = TRUE,
  lang = "en"
)
```

## Arguments

- result:

  Output of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- xtitle, ytitle:

  Axis titles.

- show_original:

  Show the curve fitted on all standards (if there are exclusions).

- lang:

  Language of the legend.

## Value

A ggplot2 object.

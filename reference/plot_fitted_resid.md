# Plot Residuals vs. Concentration

Residuals are on the scale of the fit; weighted residuals are shown for
weighted fits. The wells excluded by the user are red crosses, as on the
standard curve (see
[`resid_points()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/resid_points.md)).
The concentration axis is the same as on the standard curve (see
[`plot_standard_curve()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/plot_standard_curve.md)).

## Usage

``` r
plot_fitted_resid(result, xtitle = "", lang = "en")
```

## Arguments

- result:

  Output of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- xtitle:

  Title of the concentration axis.

- lang:

  Language of the residual axis title.

## Value

A ggplot2 object.

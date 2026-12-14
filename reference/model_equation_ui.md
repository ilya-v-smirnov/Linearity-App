# Equation of a Calibration Model

The equation of the fitted model with the names of the coefficients of
[`get_coef_ci()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/get_coef_ci.md)
(`C` is the concentration, `OD` the background-subtracted optical
density). LRM and QRM are on log10 scales unless fitted on untransformed
values; LIN and QUAD on the original scale.

## Usage

``` r
model_equation_ui(fit)
```

## Arguments

- fit:

  A `lin_fit` object.

## Value

A shiny tag.

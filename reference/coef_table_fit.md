# Coefficients and Confidence Intervals of a Fit

The parameters of the model (for the logistic models `c` rather than its
logarithm) and, for a 5PL, the concentration at the midpoint of the
response `C50` (see
[`log_c50()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/log_c50.md)),
whose interval comes from the delta method on log(C50).

## Usage

``` r
coef_table_fit(fit, level = 0.95)
```

## Arguments

- fit:

  A `lin_fit` object.

- level:

  Confidence level.

## Value

A data.frame with `coef`, `est`, `ci.lower`, `ci.upper`.

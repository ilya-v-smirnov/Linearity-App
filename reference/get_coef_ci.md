# Extract Coefficients and Confidence Intervals

Extract Coefficients and Confidence Intervals

## Usage

``` r
get_coef_ci(fit, round_fun = NULL, round_par = NULL)
```

## Arguments

- fit:

  A fitted calibration (`lin_fit`, see
  [`fit_curve()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/fit_curve.md)).

- round_fun:

  Optional rounding function (e.g. `signif`).

- round_par:

  Optional rounding parameter.

## Value

A data.frame with columns `coef`, `est`, `ci.lower`, `ci.upper`; for a
5PL the last row `C50` is the concentration at the midpoint of the
response, which `c` is not (see
[`coef_table_fit()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/coef_table_fit.md)).

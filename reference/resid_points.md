# Residuals of the Standard Wells

The residuals of the wells of the fit and those of the wells excluded by
the user, against the same curve, on the scale of the fit (weighted for
a weighted fit; the weight of an excluded well comes from its own
signal, as for any point outside the fit). An excluded well without a
residual (no positive signal on a log scale) is left out.

## Usage

``` r
resid_points(result)
```

## Arguments

- result:

  Output of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

## Value

A data.frame with `key`, `conc`, `y` (the residual shown) and
`excluded`.

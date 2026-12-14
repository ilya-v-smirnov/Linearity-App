# Weight Function for a Calibration

The weights are inverse to the variance of the OD that a scheme assumes:
`1/y2` is a constant CV. A fit on log10(OD) needs the variance of the
logarithm, var(log10 OD) ~ var(OD) / OD^2, so there the fixed schemes
are multiplied by OD^2: `1/y2` gives equal weights, as the logarithm
already makes a constant CV a constant scatter. `none` is equal weights
on the scale of the model.

## Usage

``` r
weight_function(weights, x, y, log_scale = FALSE)
```

## Arguments

- weights:

  Weighting code (see
  [`weighting_schemes()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/weighting_schemes.md)).

- x, y:

  Concentrations and ODs of the standards used in the fit.

- log_scale:

  Whether the model is fitted on log10(OD) (see
  [`model_log_scale()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/model_log_scale.md)):
  the scale of the weights, on which the variances of the replicates are
  estimated for `power`.

## Value

A list with `fun(x, y)` returning unnormalised weights, `theta` (for
`power`; within 0-4 on the OD scale and the equivalent -2-2 on log
scales) and `notes`.

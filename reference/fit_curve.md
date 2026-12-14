# Fit a Calibration Curve

Fit a Calibration Curve

## Usage

``` r
fit_curve(standard_data, model = "LRM", linear = FALSE, weights = "none")
```

## Arguments

- standard_data:

  Background-subtracted standards with `conc` and `OD`.

- model:

  Model code (see
  [`calibration_models()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calibration_models.md)).

- linear:

  For LRM and QRM: fit on untransformed values instead of log10 scales
  (as LIN and QUAD).

- weights:

  Weighting code (see
  [`weighting_schemes()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/weighting_schemes.md)).

## Value

A `lin_fit` object: list with `model`, `log_scale`, `weights`, `par`
(internal parameters; for the polynomial models `a` is the intercept,
`b` the linear and `c` the quadratic coefficient), `vcov`, `df`,
`sigma`, `rss` (weighted residual sum of squares), `loglik`, `x`, `y`,
`w`, `keys` (well IDs from `.key`, `NULL` without them), `interval`
(monotonic interval for the inverse of a quadratic curve, `NULL` until
[`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md)
sets it), `conc_range`, `weight_fun`, `w_scale`, `theta`, `notes` and,
for the polynomial models, the underlying `lm` object in `object`. Stops
with `error.coef_not_estimable` when a coefficient of a polynomial model
cannot be estimated (rank-deficient design, as over a range of
concentrations too narrow to separate the linear and quadratic terms).

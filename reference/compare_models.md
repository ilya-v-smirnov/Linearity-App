# Compare Calibration Models

Fits all models with the same weighting to the common set of calibration
wells and reports the number of parameters, AIC and BIC on the OD scale,
R-squared (OD scale), the mean and maximum absolute error of
back-calculated standards (%) and the lack-of-fit p-value. The errors
use the standards with a back-calculated concentration; `n.failed`
counts the others (failed inversions).

## Usage

``` r
compare_models(standard_data, linear = FALSE, weights = "none")
```

## Arguments

- standard_data:

  Common set of calibration wells: background-subtracted standards after
  the exclusions by the user, before the restrictions of the models
  (`calibration_pool` of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md));
  with `.key` (well IDs), otherwise the rows are numbered. Wells with a
  missing OD are not counted.

- linear, weights:

  See
  [`fit_curve()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/fit_curve.md).

## Value

A data.frame with one row per model; models that cannot be fitted have
`NA` statistics. Besides the statistics: `n.used` (wells in the fit),
`n.failed` (wells of the fit without a back-calculated concentration),
`n.available` (wells of the common set), `status` (`"ok"`,
`"too_few_levels"`, `"not_converged"` (no start of the optimiser
converged, see
[`fit_logistic()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/fit_logistic.md)),
`"not_estimable"` (a polynomial whose terms cannot be separated on these
concentrations, see
[`fit_curve()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/fit_curve.md))
or `"fit_failed"`), `n.levels` (standard levels the model can use) and
`n.levels.required` (the number of parameters plus one, as for the
calibration), the list columns `wells` (IDs of the wells used; `NULL` if
not fitted) and `dropped` (IDs left out by the restrictions of the
model) and `lowest.aic`.

## Details

Each model uses every well of `standard_data` it can use: the log-log
models leave out wells with OD \<= 0 (no logarithm), the others use all
of them. The wells used by each model are kept; AIC and BIC are
comparable only between fits on the same wells (see
[`same_wells()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/same_wells.md)),
so the model with the lowest AIC is marked only then.

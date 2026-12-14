# Is a Model Fitted on log10 Scales?

Is a Model Fitted on log10 Scales?

## Usage

``` r
model_log_scale(model, linear = FALSE)
```

## Arguments

- model:

  Model code (see
  [`calibration_models()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calibration_models.md)).

- linear:

  For LRM and QRM: fit on untransformed values.

## Value

`TRUE` for the log-log models (`LRM`, `QRM` unless `linear`).

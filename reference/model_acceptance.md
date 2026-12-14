# Acceptance of the Calibration by Each Model

Acceptance of the Calibration by Each Model

## Usage

``` r
model_acceptance(results)
```

## Arguments

- results:

  A named list (by model code) of outputs of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md)
  with the same data, background, exclusions and criteria; `NULL` for a
  model that cannot be calculated.

## Value

A data.frame with `model`, `n.pass`, `n.levels` and `status` (see
[`calibration_acceptance()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calibration_acceptance.md);
`NA` without a calibration).

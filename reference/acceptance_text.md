# Acceptance of the Calibration by a Model as Text

Acceptance of the Calibration by a Model as Text

## Usage

``` r
acceptance_text(acceptance, models)
```

## Arguments

- acceptance:

  Output of
  [`model_acceptance()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/model_acceptance.md),
  or `NULL`.

- models:

  Model codes, in the order of the rows.

## Value

`"6/7 ✓"` (accepted), `"6/7 ⚠"` (accepted, the CV unavailable at too
many levels) or `"5/7 ✗"` (rejected); empty where there is no
calibration or no `acceptance`.

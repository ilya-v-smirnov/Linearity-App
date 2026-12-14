# Common Set of Calibration Wells

The standards after the background subtraction, the exclusions by the
user and the rule of the method for a signal at or below the background,
before the restrictions of any model. It does not depend on the model
chosen, so that the models can be compared (see
[`compare_models()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/compare_models.md))
even when the chosen one cannot be fitted.

## Usage

``` r
calibration_pool(data, nc_value = 0, exclude = NULL, at_blank = "range")
```

## Arguments

- data:

  Input data (with or without `.key`, see
  [`well_keys()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/well_keys.md)).

- nc_value:

  Background value subtracted from all ODs.

- exclude:

  Standard points excluded by the user: a data.frame with `key` and
  `reason`, or `NULL`.

- at_blank:

  Rule for a signal at or below the background (see
  [`blank_rules()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/blank_rules.md)).

## Value

The standard rows with `.key` and the background-subtracted `OD`.

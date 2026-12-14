# Select Standard Wells Usable for Fitting

Standards with a missing OD, a non-positive OD after background
subtraction (on log scales, or with the rule `"exclude"`, see
[`blank_rules()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/blank_rules.md)),
or excluded by the user are not used for fitting.

## Usage

``` r
split_standards(
  standard_data,
  log_scale = TRUE,
  exclude = NULL,
  at_blank = "range"
)
```

## Arguments

- standard_data:

  Background-subtracted standard rows with `.key`.

- log_scale:

  Logical; `TRUE` if the model is fitted on log10 scales.

- exclude:

  Data.frame with columns `key` and `reason`, or `NULL`.

- at_blank:

  Rule for a signal at or below the background (see
  [`blank_rules()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/blank_rules.md)).

## Value

A list with `used` and `excluded` data.frames; `excluded` has a `reason`
column with flag codes and a `comment` column with the user's reason.

# Background in the Report

The roles subtracted, the wells used, their mean OD and SD, and the
wells excluded by the user from these roles.

## Usage

``` r
background_lines(bg, lang = "en", reasons = FALSE)
```

## Arguments

- bg:

  The `background` element of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md)
  (see
  [`background_summary()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_summary.md)).

- lang:

  Language code.

- reasons:

  Whether the excluded wells are listed with their reasons.

## Value

A list of `line` blocks.

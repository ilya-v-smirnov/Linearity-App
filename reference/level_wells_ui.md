# Wells of a Standard Level as a Table

Wells of a Standard Level as a Table

## Usage

``` r
level_wells_ui(result, i, lang)
```

## Arguments

- result:

  Output of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- i:

  Row of `result$quality$standards`.

- lang:

  Language code.

## Value

A shiny tag: one row per well (see
[`level_wells()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/level_wells.md))
with the corrected OD, the back-calculated concentration, the bias and
whether the well is in the fit, or why not.

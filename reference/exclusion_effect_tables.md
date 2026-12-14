# Tables of the Effect of Excluded Points for Display

Tables of the Effect of Excluded Points for Display

## Usage

``` r
exclusion_effect_tables(effect, lang = "en", round_fun = signif, round_par = 3)
```

## Arguments

- effect:

  Output of
  [`exclusion_effect()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/exclusion_effect.md),
  or `NULL`.

- lang:

  Language code.

- round_fun, round_par:

  Rounding of the coefficients and concentrations.

## Value

A list with the data.frames `coefs`, `back_calc` and `summary` with
translated column names, or `NULL` without exclusions.

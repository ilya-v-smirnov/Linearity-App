# Background Correction as a Table

Background Correction as a Table

## Usage

``` r
background_table(bg, lang = "en")
```

## Arguments

- bg:

  The `background` element of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md)
  (see
  [`background_summary()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_summary.md)).

- lang:

  Language code.

## Value

A data.frame with translated column names: the roles used, the wells
used out of the wells of these roles (e.g. `3/4`), their mean OD, SD and
the value subtracted.

# Wells of the Background Roles for Display

Wells of the Background Roles for Display

## Usage

``` r
background_wells_table(bg, lang = "en")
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

A data.frame with translated column names: role, position, OD, deviation
from the value subtracted (empty when nothing is subtracted) and the
status of the well (used, excluded by the user with the reason, or of a
role left out); by role in the order of
[`background_roles()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_roles.md),
then in the order of the plate, so that an exclusion does not move a
row. `NULL` without background wells.

# Background Correction of a Plate

Background Correction of a Plate

## Usage

``` r
background_summary(data, roles, exclude = NULL, subtract = length(roles) > 0)
```

## Arguments

- data:

  A data.frame with columns `type`, `OD` and optionally `.key` (well
  IDs, see
  [`well_keys()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/well_keys.md)).

- roles:

  Roles of the wells subtracted as background (see
  [`background_roles()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_roles.md));
  `character(0)` subtracts nothing.

- exclude:

  Background wells excluded by the user: a data.frame with `key` and
  `reason`, or `NULL`.

- subtract:

  Whether background subtraction was chosen. `FALSE` (the default
  without roles) is the explicit choice of no subtraction; `TRUE`
  without roles means that subtraction was chosen but no role ticked.

## Value

A list with `roles`, `keys` and `od` (the wells used), `n`, `n_roles`
(wells of the chosen roles, used or not), `mean`, `sd` (`NA` with fewer
than two wells), `status` (`"ok"`: the background is the mean of the
wells used; `"none"`: no subtraction was chosen; `"unavailable"`:
subtraction was chosen, but no well is usable or no role is ticked),
`empty` (`TRUE` when `status` is `"unavailable"`), `value` (the value
subtracted: the mean; 0 otherwise), `unused` (a named vector with the
number of wells of the roles left out), `wells` (all wells of the
background roles: `role`, `key`, `OD`, `used`, `excluded`, `reason`) and
`scatter` (see
[`blank_scatter()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/blank_scatter.md)).

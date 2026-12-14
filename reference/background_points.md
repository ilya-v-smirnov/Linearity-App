# Points of the Background Plot

The wells of the background roles, then the standards as measured, each
group at its own position on the x axis: the roles in the order of
[`background_roles()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_roles.md),
then the standard levels from the lowest; the points of a group are
spread around its position.

## Usage

``` r
background_points(bg, standards = NULL, lang = "en", shown = NULL)
```

## Arguments

- bg:

  The `background` element of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md)
  (see
  [`background_summary()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_summary.md)).

- standards:

  All standard wells of the plan as measured: a data.frame with `conc`
  and `OD` (`NA` where it is missing), or `NULL`.

- lang:

  Language code.

- shown:

  Concentrations of the standard levels shown (as character, see
  [`as.character()`](https://rdrr.io/r/base/character.html)), or `NULL`
  for all; the IDs of the levels (S1, S2, ...) are those of the whole
  plan (see
  [`standard_level_map()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/standard_level_map.md)).

## Value

A data.frame with `x`, `OD`, `group` (index of the group), `kind`
(`"used"`, `"unused"`, `"excluded"` or `"standard"`), `key` and `role`,
with the attributes `labels` (labels of the groups) and `n_roles`
(number of background groups).

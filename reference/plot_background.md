# Plot of the Background Wells

The OD of every well of a background role next to the standards as
measured (from the lowest level), so that the scatter of the blanks can
be judged against the signal of the calibrators. Wells used are filled,
wells of a role left out open, wells excluded by the user red crosses;
the dashed line is the value subtracted. A click on a background well
excludes or restores it. Standard levels can be hidden (`shown`), e.g.
strong ones that compress the scale of the blanks; the OD axis follows
the points shown.

## Usage

``` r
plot_background(bg, standards = NULL, lang = "en", shown = NULL)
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

A ggplot2 object, or `NULL` without background wells.

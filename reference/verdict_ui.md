# Verdict of the Calibration

A green, orange or red box with the acceptance of the calibration (the
standards only; the quality controls are assessed in the result
summary). The title gives the decision and the number of levels passed
(orange: the levels whose CV is unavailable instead). Below: the
accepted range (or the rule of acceptance that is not met) and one line
for each level that needs attention (see
[`verdict_levels()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/verdict_levels.md)):
the criterion failed, its value and limit, and where the level is. Each
line opens on the wells of its level (see
[`level_wells_ui()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/level_wells_ui.md)).
A rejected calibration ends with the range applied to the samples, whose
concentrations are not reportable. With an unavailable background (see
[`background_summary()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_summary.md))
the verdict is suspended: a red box says so instead.

## Usage

``` r
verdict_ui(result, lang, unit = "")
```

## Arguments

- result:

  Output of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- lang:

  Language code.

- unit:

  Concentration unit appended to the range (e.g. `"nM"`); empty for
  none.

## Value

A shiny tag.

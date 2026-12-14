# Verdict of the Calibration as Text

The decision and the lines of
[`verdict_ui()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/verdict_ui.md)
without the levels that need attention; the status of the calibration in
the short report. With an unavailable background the verdict is
suspended and says so.

## Usage

``` r
verdict_text(result, lang, unit = "")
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

A list with `status` (`"accepted"`, `"no_cv"`, `"rejected"` or
`"background"`), `title` and the lines before (`head`) and after
(`tail`) the levels.

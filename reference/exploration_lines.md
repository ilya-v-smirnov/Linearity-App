# Exploratory Values in the Report

One line for each choice of the exploration mode: the direction of the
extrapolation; the non-detects (below the LOD, or with a signal at or
below the background when the value is fixed or the LOD is not used;
without a value when none is assigned); the LOD and its origin, or why
it is not used, when a value from it was chosen; the value given to the
non-detects.

## Usage

``` r
exploration_lines(result, lang = "en", unit = "", digits = 3)
```

## Arguments

- result:

  Output of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- lang:

  Language code.

- unit:

  Concentration unit appended to the LOD and the value (e.g. `"nM"`);
  empty for none.

- digits:

  Significant digits of the values shown.

## Value

A list of `line` blocks (see
[`report_blocks()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_blocks.md)),
or `NULL` without the exploration mode.

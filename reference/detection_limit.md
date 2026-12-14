# Limit of Detection of a Run

The limit of detection (LOD) as a concentration in the well, with the
signal (background-subtracted OD) at which the curve reaches it:

## Usage

``` r
detection_limit(fit, lod, bg, lloq, increasing)
```

## Arguments

- fit:

  A `lin_fit` object.

- lod:

  A positive concentration or `"blank"`.

- bg:

  Background correction (see
  [`background_summary()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_summary.md)).

- lloq:

  Lower limit of the quantification range.

- increasing:

  Whether the curve increases (see
  [`curve_increasing()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/curve_increasing.md)).

## Value

A list with `source` (`"manual"` or `"blank"`), `value` (the LOD, `NA`
when it cannot be determined), `od` (its signal), `n` (background wells
of the experimental LOD), `sd` (their SD) and `status`: `"ok"`, or why
the LOD is not used: `"decreasing"`, `"no_background"` (no background
subtracted), `"few_blanks"` (fewer than three wells), `"no_solution"`
(the curve does not reach 3 SD) or `"above_lloq"`.

## Details

- a value entered by the user (a LOD known for the method);

- `"blank"`: the experimental LOD of the run, f^-1(3 SD) of the
  background wells subtracted (their mean is the zero of the corrected
  signal). It needs at least three such wells; it is not a validated
  limit.

The LOD is used only on a curve that increases with the concentration (a
weak signal means a low concentration) and only below the lowest
calibrator of the quantification range.

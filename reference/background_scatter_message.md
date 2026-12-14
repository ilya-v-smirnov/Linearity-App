# Warning About the Background Wells and the Lowest Calibrator

Warning About the Background Wells and the Lowest Calibrator

## Usage

``` r
background_scatter_message(bg)
```

## Arguments

- bg:

  The `background` element of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md)
  (see
  [`background_summary()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_summary.md)).

## Value

A `lin_message` for the finding of
[`blank_scatter()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/blank_scatter.md):
the net signal of the lowest calibrator at or below the background, or
the range of the background wells above that signal.

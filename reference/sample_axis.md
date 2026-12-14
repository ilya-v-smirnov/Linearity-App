# Concentration Axis of the Sample Figure

Set by the wells used in the result and the spread of their groups, so
that an exploratory value (a zero on a logarithmic axis, a far
extrapolation) cannot change it; such values are drawn at the edge of
the axis. Without used wells the axis follows the exploratory values.

## Usage

``` r
sample_axis(used, groups, estimates = numeric(0))
```

## Arguments

- used:

  Concentrations of the wells used.

- groups:

  `groups` element of
  [`sample_figure_data()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/sample_figure_data.md).

- estimates:

  Values of the other wells.

## Value

A list with `log` (logical) and `limits`.

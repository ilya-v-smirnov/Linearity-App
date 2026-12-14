# Intervals Too Wide to Inform

A confidence interval whose limits differ (as a ratio) by more than the
lowest and the highest standards do does not place the concentration
even within the calibration: it occurs near the plateau or the turning
point of a curve, or with an OD of very low weight. Its limits, which
may reach many orders of magnitude, are not shown.

## Usage

``` r
wide_interval(lower, upper, standards)

standards_fold(standards)
```

## Arguments

- lower, upper:

  Limits of the intervals (see
  [`inverse_predict_ci()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/inverse_predict_ci.md)).

- standards:

  Concentrations of the standards of the fit.

## Value

`wide_interval()`: a logical vector, `FALSE` without an interval.
`standards_fold()`: the ratio of the highest to the lowest standard
above zero.

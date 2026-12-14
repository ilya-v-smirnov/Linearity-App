# Concentration for a Given OD (Inverse of the Curve)

A quadratic curve is inverted on the branch of the parabola that holds
the working interval (see
[`working_interval()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/working_interval.md)).
If the vertex lies strictly inside the interval, an OD can match two
concentrations: there is no solution (no root is chosen). A zero
quadratic coefficient gives a straight line. ODs outside the range of
the logistic asymptotes have no solution.

## Usage

``` r
inverse_fun(fit, od, par = fit$par)
```

## Arguments

- fit:

  A `lin_fit` object.

- od:

  Background-subtracted OD.

- par:

  Internal parameter vector.

## Value

Concentrations (`NA` where there is no solution or OD \<= 0 on log
scales).

# Covariance Matrix of Logistic Parameters

sigma^2 (J' W J)^-1 with the Jacobian J of the curve computed
numerically. Parameters are considered not identifiable from the
standards when the condition number of J' W J exceeds 1e10 (typically
the upper asymptote is not reached; the standard error of log c is then
\> 10). If the matrix cannot be inverted at all, a pseudo-inverse is
used (`exact = FALSE`) so that concentrations still get confidence
intervals.

## Usage

``` r
logistic_vcov(model, par, x, w, sigma)
```

## Arguments

- model:

  `"4PL"` or `"5PL"`.

- par:

  Internal parameters.

- x, w:

  Concentrations and weights.

- sigma:

  Residual standard error.

## Value

A list with `vcov`, `identifiable` and `exact`.

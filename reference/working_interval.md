# Working Interval of a Fit

The interval of concentrations used for quantification: the monotonic
interval set by the user (`fit$interval`), otherwise the range of the
standards of the fit.

## Usage

``` r
working_interval(fit, scale = FALSE)
```

## Arguments

- fit:

  A `lin_fit` object.

- scale:

  If `TRUE`, on the scale of the fit (log10 for log-log models).

## Value

Numeric vector of length 2.

# Control of the Levenberg-Marquardt Fits

The limit on the calls to the residual function is set from the limit on
the iterations (an iteration of `nls.lm` without an analytic Jacobian
takes at least one call per parameter and one more), so that the
iterations are the limit that applies; the default of `nls.lm` (100
calls per parameter) stops a slow fit after about a hundred iterations.
`nls.lm` does not iterate more than 1024 times.

## Usage

``` r
logistic_control(n_par)
```

## Arguments

- n_par:

  Number of parameters.

## Value

An `nls.lm.control` list.

# Vertex of a Quadratic Fit

Vertex of a Quadratic Fit

## Usage

``` r
quad_vertex(fit, par = fit$par)
```

## Arguments

- fit:

  A `lin_fit` object.

- par:

  Internal parameter vector.

## Value

A list with `u` (vertex on the scale of the fit), `conc` (its
concentration) and `side`: `"inside"` if it lies strictly inside the
working interval (see
[`working_interval()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/working_interval.md)),
`"below"` or `"above"` the interval; `NULL` for models other than the
quadratic ones and for a zero quadratic coefficient (a straight line).

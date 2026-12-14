# Check Monotonicity of the Calibration Curve

Only the quadratic models can turn within the working interval (the
monotonic interval set by the user or the standard range, see
[`working_interval()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/working_interval.md));
for the log-log quadratic the vertex is found on the log10 scale of the
concentration.

## Usage

``` r
is_monotonic(fit)
```

## Arguments

- fit:

  A `lin_fit` object.

## Value

`TRUE` unless the vertex lies strictly inside the working interval.

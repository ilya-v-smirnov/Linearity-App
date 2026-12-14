# Points of the Plot of the Comparison of the Background Roles

The wells of each role spread around its position on the x axis, like a
jitter, but by a fixed sequence in the order of the plate: a click finds
the well it is on, and an exclusion does not move the other points.

## Usage

``` r
comparison_points(cmp)
```

## Arguments

- cmp:

  See
  [`background_comparison()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_comparison.md).

## Value

A data.frame with `role`, `key`, `OD`, `excluded`, `x` (the position:
index of the role plus the spread) and `kind` (`"used"`: in the test,
`"untested"`: of a role not compared, `"excluded"`: by the user).

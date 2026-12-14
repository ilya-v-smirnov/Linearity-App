# Is a Value Within Its Limit?

The limits of the acceptance criteria are inclusive: a bias of exactly
+20 % passes a limit of 20 %. Computed in binary floating point, such a
value can exceed the limit by its last digit (100 \* (0.84 - 0.70) /
0.70 is 20.000000000000004), so the comparison allows a tolerance of
1e-9 of the limit, far above rounding errors and far below any
meaningful difference. Every status, highlight and plot compares with
the limits through these functions, so that they agree.

## Usage

``` r
within_limit(x, limit)

exceeds_limit(x, limit)

limit_tolerance(limit)
```

## Arguments

- x:

  Values (a bias or a deviation is taken in absolute value).

- limit:

  Limits (recycled).

## Value

`within_limit()`: `TRUE` where `|x|` is within the limit, `FALSE` where
it exceeds it or is `NA`. `exceeds_limit()`: `TRUE` where `|x|` exceeds
the limit, `FALSE` where it is within it or is `NA`.
`limit_tolerance()`: the tolerance of each limit.

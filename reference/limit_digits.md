# Decimals That Tell a Value From Its Limit

A value shown next to a verdict must lie on the side of the limit that
the verdict says: a bias of 20.04 % fails a limit of 20 %, but shown
with one decimal it reads 20.0. One decimal is used by default; where
the value so rounded equals a threshold (`center - limit` or
`center + limit`) while the value itself does not, more decimals are
used, up to `max_digits`, until the shown value differs from the
threshold.

## Usage

``` r
limit_digits(x, limit, center = 0, digits = 1L, max_digits = 4L)
```

## Arguments

- x:

  Values.

- limit:

  Allowed deviation from `center` (recycled).

- center:

  Centre of the allowed interval (recycled): 0 for a bias or a CV, 100
  for a recovery.

- digits, max_digits:

  Default and largest number of decimals.

## Value

Integer vector of decimals, one per value.

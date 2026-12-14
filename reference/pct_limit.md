# Format Percentages Against Their Limit

Format Percentages Against Their Limit

## Usage

``` r
pct_limit(x, limit, center = 0)
```

## Arguments

- x:

  Values.

- limit:

  Allowed deviation from `center` (recycled).

- center:

  Centre of the allowed interval (recycled): 0 for a bias or a CV, 100
  for a recovery.

## Value

Character vector: the values with the decimals of
[`limit_digits()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/limit_digits.md)
(one by default), `""` for `NA`.

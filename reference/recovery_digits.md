# Decimals of the Recoveries Shown

Decimals of the Recoveries Shown

## Usage

``` r
recovery_digits(recovery, bias_limit = NULL)
```

## Arguments

- recovery:

  Recoveries (%) of the quality controls.

- bias_limit:

  Allowed bias (%) of each, or `NULL`.

## Value

Integer vector: one decimal, more for a recovery that would read as 100
% +- the limit while it is not (see
[`limit_digits()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/limit_digits.md)).

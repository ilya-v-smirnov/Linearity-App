# Concentration at the Midpoint of the Response of a 5PL

C50 = c (2^(1/g) - 1)^(1/b), where the 5PL reads (a + d) / 2; its
parameter `c` is a scale parameter, the midpoint only when g = 1.

## Usage

``` r
log_c50(par)
```

## Arguments

- par:

  Internal parameters of a 5PL (`a`, `b`, `lc`, `d`, `g`).

## Value

log(C50), `NA` when it is not defined.

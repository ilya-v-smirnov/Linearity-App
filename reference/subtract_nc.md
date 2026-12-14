# Subtract Background Values

Subtract Background Values

## Usage

``` r
subtract_nc(data, nc_value = NULL)
```

## Arguments

- data:

  A data.frame with columns `type` and `OD`.

- nc_value:

  Background value; if `NULL`, the mean of the wells of the default role
  (see
  [`default_background()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/default_background.md)).

## Value

A data.frame without background rows (all roles), with
background-subtracted `OD`.

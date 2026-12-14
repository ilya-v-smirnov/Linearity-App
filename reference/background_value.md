# Estimate the Background Value

The background is the arithmetic mean of the background ODs, whatever
their sign (the same rule for every plate).

## Usage

``` r
background_value(od)
```

## Arguments

- od:

  Numeric vector of background ODs.

## Value

A list with `value` and `notes` (list of `lin_message`).

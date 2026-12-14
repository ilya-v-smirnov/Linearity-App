# Order of Wells

Order of Wells

## Usage

``` r
well_order(well, by = "column")
```

## Arguments

- well:

  Well names, e.g. `c("B1", "A2")`.

- by:

  `"column"` (A1, B1, ..., A2, B2, ...) or `"row"` (A1, A2, ..., B1, B2,
  ...).

## Value

Integer permutation (as [`order()`](https://rdrr.io/r/base/order.html));
missing wells come last.

# Shift a Layout by One Column or Row

Shift a Layout by One Column or Row

## Usage

``` r
shift_layout(grid, direction = c("left", "right", "up", "down"))
```

## Arguments

- grid:

  Character matrix of well codes.

- direction:

  `"left"`, `"right"`, `"up"` or `"down"`.

## Value

The shifted matrix, or `NULL` when a used well would leave the plate.

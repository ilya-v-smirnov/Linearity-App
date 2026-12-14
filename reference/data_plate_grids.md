# Plate Grids of Imported Data

Plate Grids of Imported Data

## Usage

``` r
data_plate_grids(data, fill = NULL)
```

## Arguments

- data:

  Validated data with a `well` column.

- fill:

  Optional fill of the wells,
  [`plate_fill()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_fill.md)
  of `data`.

## Value

A list of matrices `codes`, `values` and `types`, or `NULL` when the
data has no wells. With `fill`, `values` holds its texts and the list
has the matrices `colours` (`NULL` when the fill keeps the colours of
the types) and `keys`, and its `legend`.

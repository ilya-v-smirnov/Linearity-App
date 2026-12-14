# Read a Plate Maps Workbook

See
[plate_maps_format](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_maps_format.md).

## Usage

``` r
read_plate_maps(path)
```

## Arguments

- path:

  File path.

## Value

A data.frame with one row per well with a type, columns `well`, `type`
and one column per sheet with a grid, and an attribute `problems`.

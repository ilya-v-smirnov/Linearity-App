# Read a Plate Grid from a Sheet

Finds a cell `A` (row label) with `1` (column label) diagonally above it
and reads the grid of consecutive row letters and column numbers. The
grid may start anywhere on the sheet.

## Usage

``` r
read_grid(path, sheet)
```

## Arguments

- path:

  File path.

- sheet:

  Sheet name.

## Value

A character matrix with row names (letters) and column names (numbers).

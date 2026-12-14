# Remove Quality Controls Above a Number of Levels

Remove Quality Controls Above a Number of Levels

## Usage

``` r
trim_qc(grid, n)
```

## Arguments

- grid:

  Character matrix of well codes.

- n:

  Number of QC levels to keep (`QC1...QCn`).

## Value

The matrix with the wells of other QC levels emptied.

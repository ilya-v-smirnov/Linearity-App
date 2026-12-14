# Replicate Sets Split by Additional Columns

Wells of a sample at one dilution (same name and date) whose code or
additional columns differ belong to separate replicate sets: they are
not replicates of each other. Usually a preparation or a plate; a column
that changes from well to well (e.g. a comment) splits the replicates
too.

## Usage

``` r
technical_split(result)
```

## Arguments

- result:

  Well-level sample results.

## Value

A list with `n` (samples at a dilution split into several sets) and
`columns` (the columns that split them), or `NULL` for none.

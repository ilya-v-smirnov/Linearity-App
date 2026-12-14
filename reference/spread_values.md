# Place a List of Values on the Plate

The values are given to the samples in the order of filling, each to
`per` samples in a row; the replicates of a sample share its value. With
`replicates = FALSE`, and for the wells that are not samples, the value
is given well by well. `cycle` starts the list again when it ends, e.g.
the same dilutions for each sample.

## Usage

``` r
spread_values(
  layout,
  wells,
  values,
  per = 1,
  cycle = FALSE,
  by = "column",
  replicates = TRUE
)
```

## Arguments

- layout:

  Character matrix of well codes.

- wells:

  Names of the wells to fill.

- values:

  The values.

- per:

  Number of samples in a row with the same value.

- cycle:

  Whether the list is repeated.

- by:

  Filling direction: `"column"` or `"row"`.

- replicates:

  Whether the replicates share the value.

## Value

A list: `values`, a character vector named by the wells (those left
without a value are not in it), `empty`, the number of samples or wells
left without a value, and `unused`, the number of values not placed.

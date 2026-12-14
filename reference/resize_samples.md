# Change the Number of Samples on a Layout

Extra samples are removed from the end (the highest numbers, with all
their replicates); new samples take the empty wells after the first well
of the last sample, then the empty wells before it (see
[`place_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/place_samples.md)).

## Usage

``` r
resize_samples(
  grid,
  n,
  by = "column",
  sample_reps = 1,
  sample_dir = "horizontal"
)
```

## Arguments

- grid:

  Character matrix of well codes.

- n:

  New number of samples.

- by:

  Filling direction: `"column"` or `"row"`.

- sample_reps:

  Replicates per new sample.

- sample_dir:

  Direction of the replicates: `"horizontal"` or `"vertical"`.

## Value

The edited matrix; an error when the plate has too few empty wells.

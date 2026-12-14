# Grow Samples from Selected Wells

Each selected well starts a sample whose `reps` replicates go to the
right of it (`direction = "horizontal"`) or down from it (`"vertical"`).
The selected wells are taken in the order of the rows (horizontally) or
of the columns (vertically); a well already taken by an earlier sample
starts none. A sample stops at the edge of the plate and at a used well
that is not selected, so it may have fewer replicates.

## Usage

``` r
grow_samples(grid, idx, reps = 1, direction = "horizontal")
```

## Arguments

- grid:

  Character matrix of well codes.

- idx:

  Linear (column-major) indices of the selected wells.

- reps:

  Replicates per sample.

- direction:

  `"horizontal"` or `"vertical"`.

## Value

The matrix with the new samples under temporary codes `X.1`, `X.2`, ...
(see
[`renumber_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/renumber_samples.md)).

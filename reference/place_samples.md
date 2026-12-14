# Place New Samples on a Layout

Each new sample takes `reps` empty wells side by side: in one row
(`direction = "horizontal"`) or in one column (`"vertical"`). Its first
well is taken in the order of filling, from the position `from` of that
order and, when `wrap`, then from the start of the plate. The new
samples get temporary codes `X.1`, `X.2`, ... (see
[`renumber_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/renumber_samples.md)).

## Usage

``` r
place_samples(
  grid,
  n,
  by = "column",
  reps = 1,
  direction = "horizontal",
  from = 1,
  wrap = FALSE
)
```

## Arguments

- grid:

  Character matrix of well codes.

- n:

  Number of new samples.

- by:

  Filling direction: `"column"` or `"row"`.

- reps:

  Replicates per sample.

- direction:

  `"horizontal"` or `"vertical"`.

- from:

  Position in the order of filling of the first well tried.

- wrap:

  Whether the wells before `from` are tried afterwards.

## Value

A list: `grid`, the edited matrix, and `n`, the number of samples placed
(fewer than asked when the plate has no room).

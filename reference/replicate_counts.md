# Wells Planned and Usable in Each Replicate Set

Wells Planned and Usable in Each Replicate Set

## Usage

``` r
replicate_counts(result)
```

## Arguments

- result:

  Well-level sample results.

## Value

A data.frame, one row per well: `set` (see
[`technical_sets()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/replicate_keys.md)),
`usable` (a value within the accepted range), `n.set` (wells planned in
the set) and `n.usable` (usable wells of the set).

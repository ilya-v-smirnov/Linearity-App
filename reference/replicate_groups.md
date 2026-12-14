# Rows of the Result Summary

Wells with the same values of `group_vars` form a row. Without grouping
columns, a row is a technical replicate set (see
[`technical_sets()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/replicate_keys.md)).

## Usage

``` r
replicate_groups(result, group_vars = NULL)
```

## Arguments

- result:

  Well-level results.

- group_vars:

  Grouping columns, or `NULL` for the technical sets.

## Value

Character vector of group labels.

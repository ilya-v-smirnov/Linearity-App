# Table of the Wells from the Grids of a Plate

Table of the Wells from the Grids of a Plate

## Usage

``` r
grids_table(type, grids, problems = empty_problems())
```

## Arguments

- type:

  Character matrix of the types of the wells with row and column names;
  a well with a type is a row of the table.

- grids:

  Named list of character matrices of the same shape, one per column.

- problems:

  Problems found so far (see
  [`add_problem()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/problems.md)).

## Value

The normalized table (see
[`normalize_table()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/normalize_table.md))
with the attribute `problems`.

# Aggregate Results by Grouping Parameters

Aggregate Results by Grouping Parameters

## Usage

``` r
aggregate_result(
  result,
  group_vars = "sample.name",
  round_fun = signif,
  round_par = 3
)
```

## Arguments

- result:

  Result table from
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- group_vars:

  Character vector of grouping columns.

- round_fun, round_par:

  Rounding of the aggregated statistics.

## Value

A data.frame with `n` (all wells), `n.quantified` (wells with a value
within the accepted range), `mean`, `sd`, `cv` (%), `min` and `max` of
the wells used in the sample result (column `included` when present);
`NULL` if no grouping columns are given.

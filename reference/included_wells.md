# Wells Used in the Sample Result

A well is used when it has a value within the accepted range (`conc`).
With the rule `"withhold"` (see
[`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md)),
a technical replicate set (see
[`technical_sets()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/replicate_keys.md))
planned in two or more wells that keeps a single usable well gives no
result. Only the plan counts: a well planned as single is used. The
grouping of the result summary does not change it.

## Usage

``` r
included_wells(result, criteria = qc_criteria())
```

## Arguments

- result:

  Well-level sample results.

- criteria:

  See
  [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md).

## Value

Logical vector, one element per well, in the order of `result`.

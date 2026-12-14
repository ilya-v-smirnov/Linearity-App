# Quality Assessment of the Exploratory Values

The assessment of
[`assess_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_samples.md)
on every value of the wells (`conc.est`) instead of the sample result:
the precision of the technical replicates and the agreement between
dilutions, with the limits of the method for reference. Every value from
the curve enters it (the rule `"withhold"` does not apply), and it gives
no warnings: the values are not reported. Substituted values do not
enter it: a constant would show replicates without spread and,
multiplied by the dilution factor, a trend across the dilutions that the
signal does not have.

## Usage

``` r
assess_estimates(result, range = NULL, criteria = qc_criteria())
```

## Arguments

- result:

  Well-level sample results from
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- range:

  Quantification range.

- criteria:

  See
  [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md).

## Value

As
[`assess_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_samples.md),
with `samples` (one row per technical replicate set) having the column
`sources`: the number of wells of each origin of the values, substituted
ones included (e.g. `"2 Interp + 1 Subst"`, see
[`value_source_labels()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/value_source_labels.md)).
`NULL` without exploratory values (see
[`has_estimates()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/has_estimates.md)).

# Quality Assessment of Samples

Three operations on different sets of wells:

- the precision of the replicates within a technical set: a sample at
  one dilution with one well code (see
  [`technical_sets()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/replicate_keys.md),
  [`group_precision()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/group_precision.md));

- the agreement between the dilutions of a sample (see
  [`sample_key_columns()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/replicate_keys.md),
  [`dilution_linearity()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/dilution_linearity.md));

- the descriptive statistics of the rows of the result summary, the
  groups of `group_vars`, with the worst precision and agreement of
  their sets and samples (see
  [`summarise_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/summarise_samples.md)).

## Usage

``` r
assess_samples(
  result,
  range = NULL,
  criteria = qc_criteria(),
  group_vars = NULL
)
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

- group_vars:

  Columns defining a row of the summary; `NULL` for one row per
  technical replicate set (see
  [`replicate_groups()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/replicate_groups.md)).

## Value

A list with `samples` (see
[`summarise_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/summarise_samples.md)),
`sets` (the technical replicate sets, one per sample and dilution,
whatever `group_vars`: the dilutions measured, see
[`dilution_detail_rows()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/dilution_detail_rows.md)),
`dilution` (see
[`dilution_linearity()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/dilution_linearity.md)),
`dilution_na` (see
[`dilution_not_assessable()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/dilution_not_assessable.md)),
`included` (see
[`included_wells()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/included_wells.md),
in the order of `result`) and `warnings` (list of messages).

## Details

The grouping arranges the summary only: the first two, the wells used in
the result and the warnings do not depend on it. Only the wells of the
sample result enter them (see
[`included_wells()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/included_wells.md)).

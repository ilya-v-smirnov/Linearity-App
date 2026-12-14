# Summary of Sample Replicates

The rows are the groups of `group_vars`, which only arrange the summary:
the replicates are always the technical sets (see
[`technical_sets()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/replicate_keys.md))
and the dilutions are compared within a sample (see
[`assess_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_samples.md)).
The statistics use only the wells of the sample result (see
[`included_wells()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/included_wells.md));
exploratory values do not enter them.

## Usage

``` r
summarise_samples(
  result,
  range = NULL,
  criteria = qc_criteria(),
  group_vars = NULL,
  linearity = NULL
)
```

## Arguments

- result:

  Well-level sample results from
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- range:

  Quantification range; `NULL` uses the limit inside the range
  (`sample_cv`) for every group.

- criteria:

  See
  [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md).

- group_vars:

  Columns defining a row (see
  [`replicate_groups()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/replicate_groups.md));
  `NULL` for one row per technical replicate set.

- linearity:

  Agreement between the dilutions of the sample of each well (see
  [`well_linearity()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/well_linearity.md)),
  in the order of `result`; `NULL` for none.

## Value

A data.frame with one row per group (in the order of the wells; with
`group_vars`, ordered by the columns, each in the order of its first
appearance): identification columns (`group_vars`, or those of
[`technical_columns()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/replicate_keys.md)),
the descriptive statistics `n.samples` (samples with wells in the row,
see
[`sample_keys()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/replicate_keys.md)),
`n`, `n.quantified` (wells with a value within the accepted range),
`n.included` (wells used in the result), `mean`, `sd`, `min`, `max` of
the wells used; the replicate precision `cv` (%), `cv.limit`,
`cv.status` (see
[`group_precision()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/group_precision.md));
the agreement between dilutions `cv.dilution` (% between the dilutions,
the highest of the samples of the row), `cv.dilution.limit` and
`linearity.status` (`"nonlinear"`, `"not_assessable"`, `"linear"`, the
worst of the samples of the row, or `NA` for samples at one dilution);
and `flag` (codes from
[FLAGS](https://ilya-v-smirnov.github.io/Linearity-App/reference/FLAGS.md)
separated by `"; "`). `NULL` without wells.

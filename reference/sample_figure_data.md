# Data of the Sample Figure

Data of the Sample Figure

## Usage

``` r
sample_figure_data(result, samples, group_vars, included = NULL, hide = NULL)
```

## Arguments

- result:

  Well-level sample results.

- samples:

  `samples` element of
  [`assess_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_samples.md)
  for `group_vars`.

- group_vars:

  Grouping columns.

- included:

  Wells used in the sample result (see
  [`included_wells()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/included_wells.md));
  `NULL` for all wells with a value in `conc`.

- hide:

  Grouping columns left out of the labels (the additional columns hidden
  by the user, see
  [`hideable_columns()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/hideable_columns.md));
  the groups stay the same and distinct.

## Value

A list with `groups` (one row per group: `label`, `n`, `n.quantified`,
`n.included`, `mean`, `sd`, `cv`, `cv.limit`, `cv.pass`) and `wells`
(`label`, `conc`: the value of the well in `conc` or `conc.est`,
`included`, `status`); `label` is a factor with the first group on top
of the plot.

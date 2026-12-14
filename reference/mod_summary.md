# Result Summary Step Module

The sidebar holds the additional columns of the data shown in the tables
(only those that can be hidden, see
[`hideable_columns()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/hideable_columns.md);
shown when there are some), the acceptance criteria of the samples (for
reference: they are set by the type of analysis, see
[mod_criteria](https://ilya-v-smirnov.github.io/Linearity-App/reference/mod_criteria.md))
and the download. The main area shows only the analyses the design of
the experiment allows (see
[`sample_design()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/sample_design.md)),
one table on a tab:

- the samples (`conc`, the sample result), with a sub-tab for the
  technical replicates (one row per sample at one dilution, their
  precision against the limit) when a set is planned in two or more
  wells, and one for the agreement between dilutions when a sample is
  measured at two or more dilutions (see
  [`assess_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_samples.md)).
  A design with neither is said so in place of the sub-tabs: the
  concentrations are on the Results step;

- the exploratory values (`conc.est`), with the same sub-tabs, shown
  when the exploration mode is on or a well has a value beyond the
  sample result (see
  [`assess_estimates()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_estimates.md)),
  and the design allows one of the analyses; without a value beyond the
  result it says so;

- the quality controls, when the plate has some, also without a value;

- the infographics of the samples.

## Usage

``` r
mod_summary_ui(id, lang)

mod_summary_server(id, lang, curve, rounding, analysis = shiny::reactive(NULL))
```

## Arguments

- id:

  Module id.

- lang:

  Language code.

- curve:

  List of reactives returned by
  [`mod_curve_server()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/mod_curve.md).

- rounding:

  Reactive from
  [`mod_rounding_server()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/mod_rounding.md).

- analysis:

  Reactive with the imported analysis (see
  [analysis_file](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_file.md)),
  `NULL` for none: its hidden columns are restored.

## Value

`mod_summary_server()` returns a list of reactives: `table` (the table
of the technical replicates of the sample result, see
[`quality_tables()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/quality_tables.md)),
`tables` (the tables of the sample result as exported, see
[`sample_tables()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/sample_tables.md)),
`estimates` (the same tables of the exploratory values, `NULL` without
values beyond the sample result, see
[`assess_estimates()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_estimates.md)),
`assessment` (see
[`assess_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_samples.md)),
`warnings` (translated warnings of the samples), `sheets` (the tables
the design allows, with all their columns, for the workbook of all
tables, see
[`table_sheet()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/table_sheet.md))
and `state` (the hidden columns, for the analysis file, see
[`collect_analysis()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/collect_analysis.md)).

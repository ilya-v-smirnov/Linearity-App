# Results Step Module

The sidebar holds the handling of samples outside the quantification
range (see
[mod_quant_options](https://ilya-v-smirnov.github.io/Linearity-App/reference/mod_quant_options.md)),
the rounding, the columns of the table and the download; the main area
shows the counts of the flags of the sample wells (see
[`flags_ui()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/flags_ui.md))
and the sample results with flags as an interactive table. When the
plate has quality controls, the samples and the quality controls are on
two sub-tabs; without them there are no sub-tabs.

## Usage

``` r
mod_results_ui(id, lang)

mod_results_server(
  id,
  lang,
  curve,
  by = shiny::reactive("column"),
  rounding = shiny::reactive(list(fun = signif, par = 3)),
  analysis = shiny::reactive(NULL)
)
```

## Arguments

- id:

  Module id.

- lang:

  Language code.

- curve:

  List of reactives returned by
  [`mod_curve_server()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/mod_curve.md).

- by:

  Reactive with the filling direction of the plate (`"column"` or
  `"row"`): the initial order of the wells.

- rounding:

  Reactive from
  [`mod_rounding_server()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/mod_rounding.md):
  the rounding of the concentrations shown in the table and in the cells
  of the workbook (see
  [`value_formats()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/value_formats.md));
  the values themselves keep full precision.

- analysis:

  Reactive with the imported analysis (see
  [analysis_file](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_file.md)),
  `NULL` for none: its hidden columns are restored.

## Value

`mod_results_server()` returns a list of reactives: `table` (the
translated result table at full precision with the columns chosen, with
the short column names, see
[`column_abbreviations()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/column_abbreviations.md)),
`sheets` (the tables with all their columns and the legend, for the
workbook of all tables, see
[`table_sheet()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/table_sheet.md))
and `state` (the hidden columns, for the analysis file, see
[`collect_analysis()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/collect_analysis.md)).

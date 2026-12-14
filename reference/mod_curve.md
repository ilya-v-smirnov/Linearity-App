# Standard Curve Module

Model and weighting selection, acceptance criteria of the standards,
standard curve and residual plots, warnings, exclusion of standard
points (click on a point, a reason is required), comparison of models
and the model parameters with the verdict of the run and the quality of
the standards.

## Usage

``` r
mod_curve_ui(id, lang)

mod_curve_server(
  id,
  lang,
  data,
  rounding,
  criteria = shiny::reactive(qc_criteria()),
  options = shiny::reactive(list()),
  analyte = NULL,
  analysis = shiny::reactive(NULL)
)
```

## Arguments

- id:

  Module id.

- lang:

  Language code.

- data:

  Reactive with validated input data.

- rounding:

  Reactive from
  [`mod_rounding_server()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/mod_rounding.md):
  the rounding of the coefficients and of the effect of the exclusions
  shown (not of the calculation, which keeps full precision).

- criteria:

  Reactive with acceptance criteria (see
  [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md)).

- options:

  Reactive from
  [`mod_quant_options_server()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/mod_quant_options.md):
  handling of samples outside the quantification range.

- analyte:

  Reactive with the analyte given on the Data import step (see
  [mod_import](https://ilya-v-smirnov.github.io/Linearity-App/reference/mod_import.md));
  `NULL`: not required for the exports.

- analysis:

  Reactive with the imported analysis (see
  [analysis_file](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_file.md)),
  `NULL` for none: its settings and exclusions are restored in place of
  the defaults of new data.

## Value

`mod_curve_server()` returns a list of reactives: `result` (output of
[`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md)),
`coef_table`, `notes` (translated warnings without those of the samples,
see
[`sample_warning_keys()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/sample_warning_keys.md)),
`plot_args` (axis titles), `units_ok`, `units` (the units of
concentration, e.g. `"pg/ml"`; empty for none), `export_lock` (why the
exports are locked, see
[`export_lock()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/export_lock.md)),
`analyte` (`""` when not given), `model`, `weights`, `background`
(settings), `exclusions` (user exclusions: `key`, `reason`),
`background_exclusions` (background wells excluded by the user) and
`comparison` (see
[`compare_models()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/compare_models.md))
and `effect_tables` (original and refitted calibration after exclusions,
see
[`exclusion_effect_tables()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/exclusion_effect_tables.md);
`NULL` without exclusions) and `sheets` (the tables of the step, for the
workbook of all tables, see
[`table_sheet()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/table_sheet.md))
and `state` (the settings and the exclusions, for the analysis file, see
[`collect_analysis()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/collect_analysis.md)).

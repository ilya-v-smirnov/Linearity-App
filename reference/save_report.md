# Save the Word Report

Save the Word Report

## Usage

``` r
save_report(
  file,
  date,
  title,
  plot,
  method,
  scale = NULL,
  weights = NULL,
  background = NULL,
  at_blank = NULL,
  equation = NULL,
  model_table,
  result_table,
  means_table = NULL,
  qc_table = NULL,
  exclusions = NULL,
  comparison = NULL,
  quality = NULL,
  notes = character(0),
  lang = "en",
  type = "detailed",
  exclusion_effect = NULL,
  operator = NULL,
  plate = NULL,
  exploration = NULL,
  units = NULL,
  calibration_status = NULL,
  est_table = NULL,
  est_means_table = NULL,
  est_dilution_table = NULL,
  curve_stats = NULL,
  criteria = NULL,
  diagnostics = NULL,
  analyte = NULL,
  comments = NULL
)
```

## Arguments

- file:

  Output `.docx` path.

- date:

  Analysis date (`"YYYY-MM-DD"`).

- title:

  Experiment title; it may have several lines.

- plot:

  Plot from
  [`get_plots()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/get_plots.md).

- method:

  Calibration method (text shown in the report).

- scale:

  Scale of the fit (text shown in the detailed report).

- weights:

  Weighting (text shown in the report), or `NULL` to leave it out (no
  weighting).

- background:

  The `background` element of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md)
  (see
  [`background_lines()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_lines.md)),
  or `NULL`.

- at_blank:

  Rule for a signal at or below the background (text shown in the
  report, see
  [`blank_rule_text()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/blank_rule_text.md));
  `NULL` for none (log10 scales).

- equation:

  Equation of the model (text shown before its coefficients, see
  [`model_equation_text()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/model_equation_text.md)),
  or `NULL`.

- model_table:

  Coefficients table from
  [`get_coef_ci()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/get_coef_ci.md).

- result_table:

  Sample results (in the exploration mode without the exploratory
  values, see
  [`report_result_tables()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_result_tables.md)).

- means_table:

  Optional aggregated results.

- qc_table:

  Optional quality control results.

- exclusions:

  Optional table of standard points excluded by the user.

- comparison:

  Optional table comparing the calibration models.

- quality:

  Optional quality assessment: a list with `summary` (from
  [`quality_summary()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/quality_summary.md))
  and `tables` (from
  [`quality_tables()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/quality_tables.md)).

- notes:

  Character vector of warnings.

- lang:

  Language of the report headings.

- type:

  `"detailed"` (default) or `"short"` (see
  [`report_blocks()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_blocks.md)).

- exclusion_effect:

  Optional tables comparing the calibration on all standards with the
  refitted one (see
  [`exclusion_effect_tables()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/exclusion_effect_tables.md)).

- operator, plate:

  Optional operator and plate, shown in the page header.

- exploration:

  The exploratory values of the result table: `line` blocks (see
  [`exploration_lines()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/exploration_lines.md)),
  or `NULL` without them.

- units:

  Units of concentration (text shown first in the parameters of the
  calibration), or `NULL`.

- calibration_status:

  The status of the calibration on the first page of the short report
  (see
  [`verdict_text()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/verdict_text.md)),
  or `NULL`.

- est_table:

  Exploratory values of the wells (see
  [`report_result_tables()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_result_tables.md)),
  or `NULL` without the exploration mode.

- est_means_table, est_dilution_table:

  The technical replicates and the agreement between dilutions of the
  exploratory values (see
  [`sample_tables()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/sample_tables.md));
  `NULL` without exploratory values beyond the sample result.

- curve_stats:

  The statistics of the fit shown after the equation: `line` blocks (see
  [`curve_stat_lines()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/curve_stat_lines.md)),
  or `NULL`.

- criteria:

  The acceptance criteria of a custom type of analysis (a `lin_criteria`
  object, shown after the legend, see
  [`criteria_table()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/criteria_table.md)),
  or `NULL` for none.

- diagnostics:

  The run diagnostics of the first page (see
  [`report_run_diagnostics()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_run_diagnostics.md));
  required.

- analyte:

  Optional analyte, shown under the title.

- comments:

  Optional technical comments, shown at the end of the first page; they
  may have several lines.

## Value

Called for its side effect.

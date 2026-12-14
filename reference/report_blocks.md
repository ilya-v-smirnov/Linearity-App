# Content of the Report

The report is a list of blocks; the same blocks are written to Word
([`write_report()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/write_report.md))
and shown as a preview in the app
([`report_preview()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_preview.md)).

## Usage

``` r
report_blocks(
  type = c("short", "detailed"),
  date,
  title,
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

- type:

  `"short"` or `"detailed"`.

  The parameters of a section (the background, the calibration) are a
  `params` block: a label and a value on each line, written as a table
  without lines so that the values are aligned under each other.

- date:

  Analysis date (`"YYYY-MM-DD"`).

- title:

  Experiment title; it may have several lines.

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

A list of blocks, each a list with `type` (`page_header`, `date`,
`title`, `heading`, `subheading`, `caption`, `params`, `line`, `strong`,
`text`, `legend`, `metrics` (the statistics of the fit under the plot),
`list`, `plot`, `table`, `page_break`) and its content; a `table` has an
`align` (`"left"`, or `"center"` for the coefficients of the model) and
may have `merge`, the columns whose equal cells are merged.

## Details

Both reports open with the same first page: the run diagnostics (the
analyte, the status of the run, the background, the calibration, the
model, the units, the quality controls and the samples with a result,
see
[`report_run_diagnostics()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_run_diagnostics.md)),
the plot with the statistics of the fit and, when there are a few, the
levels of the quality controls; the technical comments, when given, end
this page, a `text` block per line. Then:

- `short`: the standard curve (the equation and the coefficients, the
  standard wells excluded by the user, the standard levels that deviate
  from the plan of the wells when there are any), the quality controls
  when they did not fit on the first page, the sample results, and the
  result summary: the technical replicates and the agreement between
  dilutions;

- `detailed`: the analysis parameters, the background, the standard
  curve with the statistics of the fit, the comparison of models, the
  excluded points and their effect on the calibration, the full quality
  assessment (with the wells of all standard levels against the plan
  when a level deviates from it), the results with the quality controls,
  the result summary and the warnings.

In the exploration mode (`est_table` given) every table of results is
split in two, so that a page holds it: the sample result (`C`, under the
label of the Samples tab) and the exploratory values (`C.est`, under the
label of their tab), each with its label as a `caption` (italic,
centred); see
[`report_result_tables()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_result_tables.md).
An analysis of the samples without exploratory values beyond the sample
result says so in place of its `C.est` table.

With `criteria` (a custom type of analysis), the criteria applied follow
the legend, as a compact table under their group.

With excluded points, the model and its parameters are those of the
calibration refitted without them, as accepted by the user; the detailed
report says so in a line.

The head of the report has the date and the title; the operator and the
plate, when given, go to the page header (a `page_header` block).

In the tables, the range status (`RS`), the value source (`VS`) and the
inclusion (`Inc`) are written as compact codes (see
[`report_codes()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_code_map.md)),
explained in the legend under the last table of results.

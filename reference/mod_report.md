# Report Step Module

The sidebar holds the experiment (date chosen with a calendar, title,
operator and plate), the type of the report (short or detailed) and the
downloads: the report as Word or PDF (see
[`write_report()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/write_report.md),
[`write_report_pdf()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/write_report_pdf.md))
and all the tables of the app in one workbook (see
[`write_tables_xlsx()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/write_tables_xlsx.md)),
and the analysis file, from which the Data import step restores the run
(see
[analysis_file](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_file.md));
the main area shows a preview of the report built from the same blocks
as the files (see
[`report_blocks()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_blocks.md))
and, on a sub-tab of its own, the technical comments. The comments are
saved in the analysis file and, when asked for, end the first page of
the report.

## Usage

``` r
mod_report_ui(id, lang)

mod_report_server(
  id,
  lang,
  curve,
  summary,
  rounding = shiny::reactive(list(fun = signif, par = 3)),
  criteria_type = shiny::reactive("none"),
  sheets = list(),
  analysis = shiny::reactive(NULL),
  state = list()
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

- summary:

  List of reactives returned by
  [`mod_summary_server()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/mod_summary.md):
  the table of the technical replicates, the tables of the dilutions,
  those of the exploratory values and the assessment of the samples.

- rounding:

  Reactive from
  [`mod_rounding_server()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/mod_rounding.md):
  the rounding of the concentrations in the tables of the report (see
  [`round_result()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/round_result.md)).

- criteria_type:

  Reactive: the code of the type of analysis (see
  [`analysis_types()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_types.md));
  the criteria of a custom type end the report.

- sheets:

  List of reactives, each giving the sheets of a step for the workbook
  of all tables (see
  [`table_sheet()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/table_sheet.md)),
  in the order of the steps.

- analysis:

  Reactive with the imported analysis, `NULL` for none.

- state:

  List of functions, each giving the sections of a step for the analysis
  file (see
  [`collect_analysis()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/collect_analysis.md)).

## Details

The analysis file can be downloaded once data are loaded, whatever locks
the other exports: it saves the work, not a result. An imported analysis
fills the fields of the step; a new data file after it clears them, as
they described another run.

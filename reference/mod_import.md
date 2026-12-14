# Data Import Step Module

Step 2 of the analysis: the type of analysis and the file input
(sidebar) and the view of the imported data: summary, problems found in
the file, plate map and table. The type of analysis sets the acceptance
criteria (see
[mod_criteria](https://ilya-v-smirnov.github.io/Linearity-App/reference/mod_criteria.md)):
the file input is shown once a type is chosen, and the custom criteria
are edited in a tab of their own, next to the data. Plate workbooks and
tables are recognised automatically (see
[`read_assay()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/read_assay.md)).

## Usage

``` r
mod_import_ui(id, lang, criteria_id = "criteria")

mod_import_input_ui(id, lang, criteria_id = "criteria")

mod_import_table_ui(id, lang = "en")

mod_import_server(
  id,
  lang,
  by = shiny::reactive("column"),
  type = NULL,
  analysis = shiny::reactiveVal(NULL),
  filled = NULL
)
```

## Arguments

- id:

  Module id.

- lang:

  Language code.

- criteria_id:

  Id of the module of the acceptance criteria.

- by:

  Reactive with the filling direction of the plate (`"column"` or
  `"row"`): the order of the rows of the table.

- type:

  Reactive with the code of the type of analysis (see
  [`analysis_types()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_types.md));
  while it is `"none"` no data are passed on. `NULL`: the data are
  passed on without a type.

  The analyte (the substance determined) is required: the file input is
  shown only once it is given. Cleared after the file is loaded, the
  data are kept and the exports are locked until it is given again (see
  [`export_lock()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/export_lock.md)).

  A saved analysis (see
  [analysis_file](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_file.md))
  or an example (see
  [`demo_analyses()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/demo_analyses.md))
  is loaded from the panel under the data file; it needs no type and no
  analyte. Set in `analysis`, it is restored by every module, each its
  own settings; a run already loaded is replaced after a confirmation.
  The sub-tab of the comments is shown while an imported analysis is
  loaded and holds the same text as that of the Report step (see
  [`comments_ui()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/comments_ui.md)).
  A new data file ends the imported analysis (`analysis` becomes
  `NULL`).

  The plate filled in on the Template step is data like those of a file:
  it replaces a run already loaded after a confirmation and ends the
  imported analysis; a data file loaded afterwards takes its place.

- analysis:

  [`shiny::reactiveVal()`](https://rdrr.io/pkg/shiny/man/reactiveVal.html)
  with the imported analysis, shared by the modules; `NULL` for none.

- filled:

  Reactive with the plate passed from the Template step, a list of `id`,
  `data` and `time` (see
  [mod_template](https://ilya-v-smirnov.github.io/Linearity-App/reference/mod_template.md));
  `NULL` for none.

## Value

`mod_import_server()` returns a list of reactives: `data` (the validated
data), `file` (the uploaded file), `analyte` (the analyte, trimmed; `""`
when not given), `sheets` (the imported table and the problems found in
the file, for the workbook of all tables, see
[`table_sheet()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/table_sheet.md))
and `state` (the source file, the data and the analyte for the analysis
file; `NULL` without data).

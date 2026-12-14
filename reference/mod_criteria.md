# Acceptance Criteria Module

The type of analysis, chosen in the data import step before the file
(`mod_criteria_type_ui()`), sets the acceptance criteria (see
[`analysis_types()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_types.md)):
the presets fix every limit and rule, the custom type takes them from an
editor (`mod_criteria_edit_ui()`, a tab of the data import step shown
for this type only), starting from the values of LBA. The standard curve
and result summary steps show the criteria applied, for reference
(`mod_criteria_view_ui()`, the standards or the samples part).

## Usage

``` r
mod_criteria_type_ui(id, lang)

mod_criteria_edit_ui(id, lang)

mod_criteria_view_ui(id, lang, part = c("standards", "samples"))

mod_criteria_server(id, lang, analysis = shiny::reactive(NULL))
```

## Arguments

- id:

  Module id.

- lang:

  Language code.

- part:

  `"standards"` or `"samples"`.

- analysis:

  Reactive with the imported analysis (see
  [analysis_file](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_file.md)),
  `NULL` for none: its type and custom criteria are restored.

## Value

`mod_criteria_server()` returns a list of reactives: `criteria` (a
`lin_criteria` object; stops silently while no type is chosen), `type`
(the code of the type of analysis) and `state` (the type and the custom
criteria for the analysis file).

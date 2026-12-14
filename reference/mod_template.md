# Template Step Module

Step 1 of the analysis. The sidebar holds the parameters of the plate
layout and the download of the template (a plate maps workbook, see
[plate_maps_format](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_maps_format.md),
or a long table); the main area shows the concentrations of the standard
and the plate layout, which can be edited by selecting wells and
choosing their type (buttons grouped by kind: samples and QC, blanks,
no-capture controls), and under it what every type of well is (see
[`well_types_ui()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/well_types_ui.md)).

## Usage

``` r
mod_template_ui(id, lang)

mod_template_server(
  id,
  lang,
  analysis = shiny::reactive(NULL),
  show_import = function() NULL
)
```

## Arguments

- id:

  Module id.

- lang:

  Language code.

- analysis:

  Reactive with the imported analysis (see
  [analysis_file](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_file.md)),
  `NULL` for none: its filling direction is restored.

- show_import:

  Function that opens the Data import step, called when the filled plate
  is passed to it.

## Value

`mod_template_server()` returns a list of reactives: `layout` (the plate
layout, a character matrix), `conc` (concentrations of the standard
levels), `qc_conc` (nominal concentrations of the quality controls),
`params` (all template parameters), `by` (filling direction), `layers`
(named list of the values of the layers) and `filled` (the plate passed
to the Data import step: a list of `id`, `data` and `time`, `NULL`
before).

## Details

The other sub-tabs fill in the template in the app: the names, the dates
and the dilutions of the samples, columns added by the user and the
optical densities (see
[mod_layers](https://ilya-v-smirnov.github.io/Linearity-App/reference/mod_layers.md)).
The values stay in their wells while the layout is edited and move with
it when it is shifted; when it is built again from the parameters, they
follow the codes of the wells (see
[`carry_values()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/carry_values.md)).
The optical densities belong to the plate, not to the layout, and never
move.

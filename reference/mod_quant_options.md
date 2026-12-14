# Options for Samples Outside the Quantification Range

A switch turns the exploration mode on; its options are shown nested
under it, each level only when the choice above asks for it:

## Usage

``` r
mod_quant_options_ui(id, lang, lod_info = NULL)

mod_quant_options_server(id, lang = "en", analysis = shiny::reactive(NULL))
```

## Arguments

- id:

  Module id.

- lang:

  Language code.

- lod_info:

  Optional UI shown under the choice of the LOD (its value or why it is
  not used).

- analysis:

  Reactive with the imported analysis (see
  [analysis_file](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_file.md)),
  `NULL` for none: its options are restored.

## Value

`mod_quant_options_server()` returns a reactive list with `explore`,
`extrapolate`, `lod` (a positive number, `"blank"` or `NULL`; `NULL`
also for a known LOD that is not a positive number), `substitution`
(`"none"` also for a fixed value that is not a number of 0 or more) and
`fixed_value`, the arguments of
[`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md),
and `inputs`, the values of the inputs (see
[`quant_options()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_settings.md)).

## Details

- the extrapolation above the highest and below the lowest calibrator,
  both ticked when the mode is switched on;

- the values of the non-detects (see
  [`substitution_methods()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/substitution_methods.md)):
  a fixed value (by default 0) for the wells with OD at or below the
  blank, or a value from the limit of detection (LOD/sqrt(2) or LOD/2)
  for the wells below the LOD, the LOD being the experimental one of the
  run or a known one.

Without the mode the result holds only the values within the accepted
range.

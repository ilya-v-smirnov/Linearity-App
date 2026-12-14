# Rounding Module

Rounding Module

## Usage

``` r
mod_rounding_ui(id, lang)

mod_rounding_server(id, analysis = shiny::reactive(NULL))
```

## Arguments

- id:

  Module id.

- lang:

  Language code.

- analysis:

  Reactive with the imported analysis (see
  [analysis_file](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_file.md)),
  `NULL` for none: its rounding is restored.

## Value

`mod_rounding_server()` returns a reactive list with `fun` (rounding
function), `par` (its parameter) and `name` (`"signif"` or `"round"`).

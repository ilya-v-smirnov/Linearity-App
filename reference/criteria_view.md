# Acceptance Criteria Applied, for Reference

The type of analysis and the limits and rules of one part of the
criteria, as text in the layout of the inputs.

## Usage

``` r
criteria_view(criteria, type, part = c("standards", "samples"), lang = "en")
```

## Arguments

- criteria:

  A `lin_criteria` object (not used for the type `none`).

- type:

  Code of the type of analysis (see
  [`analysis_types()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_types.md)).

- part:

  `"standards"` or `"samples"`.

- lang:

  Language code.

## Value

A shiny tag list.

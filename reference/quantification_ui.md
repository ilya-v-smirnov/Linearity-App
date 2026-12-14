# Infographic of Quantified Samples

Shown on the infographics tab of the result summary step.

## Usage

``` r
quantification_ui(flags, lang = "en", help = NULL)
```

## Arguments

- flags:

  Flags of the sample wells.

- lang:

  Language code.

- help:

  Text of the tooltip of the title, or `NULL` for none.

## Value

A shiny tag, or `NULL` when there are no sample wells.

## Details

A horizontal bar of the sample wells: below the background (red) and
below the LLOQ (orange) on the left, quantified (green) in the middle,
above the ULOQ (blue) and other problems (grey) on the right: the
colours of the infographic of the Results step (see
[`flags_ui()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/flags_ui.md)).

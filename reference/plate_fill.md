# Fill of the Plate Map

Colours of the wells by one variable of the imported data. Sequential
scales get darker with the value: dilution and nominal concentration on
a log scale (the least diluted sample, the highest calibrator are the
darkest), OD on a linear scale from 0 to the highest OD (blanks are
almost white). In the mode `"sample_dilution"` the hue is the sample
(`sample.name`) and the lightness its dilution on the same scale for all
samples. Additional columns are categories. Wells without a value are
left white.

## Usage

``` r
plate_fill(data, mode = "type", lang = "en")
```

## Arguments

- data:

  Validated data.

- mode:

  A mode of
  [`plate_fill_modes()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_fill_modes.md).

- lang:

  Language code.

## Value

A list of vectors along the rows of `data`: `colour` (`NA` without a
value; `NULL` in the mode `"type"`, where the wells keep the colours of
their types), `text` (second line of the well) and `key` (wells with the
same key are highlighted together; `NA`: none); and `legend`, a list of
tags (`NULL` in the mode `"type"`).

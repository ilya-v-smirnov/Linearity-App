# Write a Plate Maps Template

Writes a workbook in the
[plate_maps_format](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_maps_format.md):
the `type` and `conc` sheets are filled from the layout, the cells to
fill in on the `sample.name`, `sample.date`, `dilution` and `OD` sheets
(and on the `conc` sheet for quality controls without a nominal
concentration) are marked with `X`. The values given in the app replace
the marks; every other layer is a sheet of its own, whose empty cells
stay empty.

## Usage

``` r
make_plate_maps(file, layout, conc, qc_conc = numeric(0), layers = list())
```

## Arguments

- file:

  Output `.xlsx` path.

- layout:

  Character matrix of well codes (see
  [`plate_layout_codes()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_layout_codes.md)).

- conc:

  Concentrations of the standard levels (`S1`, `S2`, ...).

- qc_conc:

  Nominal concentrations of the quality controls (`QC1`, `QC2`, ...).

- layers:

  Named list of the values given in the app, character matrices of the
  shape of the layout: `sample.name`, `sample.date`, `dilution`, `OD`
  and any other name, which becomes an additional column (see
  [plate_layers](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_layers.md)).

## Value

The path, invisibly.

## Examples

``` r
layout <- LinearityApp:::plate_layout_codes(96, n.levels = 7, n.standard = 2, n.sample = 10)
path <- tempfile(fileext = '.xlsx')
make_plate_maps(path, layout, conc = 100 / 2^(0:6))
```

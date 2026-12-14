# Long Table Template from a Plate Layout

Long Table Template from a Plate Layout

## Usage

``` r
make_long_table(
  layout,
  conc,
  by = "column",
  qc_conc = numeric(0),
  layers = list()
)
```

## Arguments

- layout:

  Character matrix of well codes (see
  [`plate_layout_codes()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_layout_codes.md)).

- conc:

  Concentrations of the standard levels (`S1`, `S2`, ...).

- by:

  Filling direction: order of the rows of the result.

- qc_conc:

  Nominal concentrations of the quality controls (`QC1`, `QC2`, ...);
  missing values stay empty.

- layers:

  Named list of the values given in the app, character matrices of the
  shape of the layout: `sample.name`, `sample.date`, `dilution`, `OD`
  and any other name, which becomes an additional column (see
  [plate_layers](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_layers.md)).

## Value

A data.frame with one row per used well: `well`, `sample.name`,
`sample.date`, `type` (see
[`type_names()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/type_names.md)),
`dilution` (1 for samples, quality controls and no-capture controls with
a sample, unless given), `conc` (standards, quality controls and
no-capture controls with a calibrator), the additional columns and `OD`
(empty unless given). The attribute `links` gives, for each row, the row
of the sample of a no-capture control with a sample (see
[`write_long_table()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/write_long_table.md)).

## Examples

``` r
layout <- LinearityApp:::plate_layout_codes(96, n.levels = 7, n.standard = 2, n.sample = 10)
head(make_long_table(layout, conc = 100 / 2^(0:6)))
#>   well sample.name sample.date     type dilution    conc OD
#> 1   A1        <NA>        <NA> standard       NA 100.000 NA
#> 2   B1        <NA>        <NA> standard       NA  50.000 NA
#> 3   C1        <NA>        <NA> standard       NA  25.000 NA
#> 4   D1        <NA>        <NA> standard       NA  12.500 NA
#> 5   E1        <NA>        <NA> standard       NA   6.250 NA
#> 6   F1        <NA>        <NA> standard       NA   3.125 NA
```

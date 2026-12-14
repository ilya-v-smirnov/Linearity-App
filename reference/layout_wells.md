# Columns of a Data Set Prepared from a Layout

Columns of a Data Set Prepared from a Layout

## Usage

``` r
layout_wells(layout, conc, by = "column", qc_conc = numeric(0))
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

## Value

A data.frame with `well`, `code`, `type`, `conc` and `target` (the row
of the sample of a no-capture control with a sample, `NA` otherwise),
one row per used well.

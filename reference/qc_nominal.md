# Nominal Concentrations of the Quality Controls on a Layout

Nominal Concentrations of the Quality Controls on a Layout

## Usage

``` r
qc_nominal(codes, qc_conc = numeric(0))
```

## Arguments

- codes:

  Well codes.

- qc_conc:

  Nominal concentrations of the levels `QC1`, `QC2`, ...

## Value

Numeric vector: the nominal concentration of `QCk` wells, `NA` for other
wells and for levels without a concentration.

# Data Set from the Layers of the Template

The data of a plate filled in the app, the same as read from the plate
maps workbook filled in with these values (see
[`read_plate_maps()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/read_plate_maps.md)).
A sample without a name is named by its code, so that the samples stay
apart.

## Usage

``` r
layers_table(layout, conc, qc_conc = numeric(0), layers = list())
```

## Arguments

- layout:

  Character matrix of well codes.

- conc:

  Concentrations of the standard levels.

- qc_conc:

  Nominal concentrations of the quality controls.

- layers:

  Named list of the values of the layers (character matrices), `OD`
  among them.

## Value

The table with the attribute `problems`; validate it with
[`check_assay()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/check_assay.md).

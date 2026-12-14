# Types of Wells

The types of the wells a plate can hold, in the order of the legends and
tables:

## Usage

``` r
well_types()
```

## Value

Character vector of well types.

## Details

- `standard`, `QC` and `sample`;

- background roles (see
  [`background_roles()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_roles.md)):
  `blank` (wash-buffer blank: the full assay with the wash buffer at the
  sample step; in colorimetric assays the reagents without sample),
  `chromogen_blank` (the chromogen and the stop solution, the background
  of the reading step), `blank_sample` (matrix without analyte taken
  through the assay), `zero` (zero calibrator) and `NC` (negative
  control, files of earlier versions);

- no-capture controls (see
  [`control_types()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/control_types.md)).

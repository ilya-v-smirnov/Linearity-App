# Layers of the Template

A layer holds the values of one column of the data set on the plate: a
character matrix of the shape of the layout (see
[`plate_layout_codes()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_layout_codes.md)),
`NA` in the wells without a value. The layers are `sample.name`,
`sample.date`, `dilution`, `OD` and any column added by the user.

## Usage

``` r
sample_layers()

layer_wells(layout, name)

layer_required(layout, name)

layer_linked(layout, name)

layer_grid(values, layout, name)

layer_count(values, layout, name)

fit_grid(values, layout)
```

## Arguments

- layout:

  Character matrix of well codes.

- name:

  Name of the layer (the column).

- values:

  Character matrix of values.

## Value

`sample_layers()`: the names of the layers of the samples.
`layer_wells()`: logical matrix, the wells open to the layer.
`layer_required()`: those to be filled in (without the QC).
`layer_grid()`: the values used, with those of the no-capture controls.
`layer_linked()`: logical matrix, the wells that take the value of a
sample. `layer_count()`: the numbers of filled wells and of wells to be
filled. `fit_grid()`: the values on a plate of the size of the layout.

## Details

The wells open to a layer depend on the layout: the samples for the name
and the date, the samples and the quality controls for the dilution (a
QC without one is not diluted), all used wells for `OD` and the columns
of the user. A no-capture control with a sample takes the name, the date
and the dilution of its sample. Values in other wells are kept but not
used: they are back when the well gets its type again.

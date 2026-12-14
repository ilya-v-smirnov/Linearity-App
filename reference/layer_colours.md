# Colours of the Values of a Layer

One hue per value of the list; the dilutions on a sequential scale, the
darker the less diluted, as on the map of the imported plate (see
[`plate_fill()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_fill.md)):
those that are not on the plate have no colour.

## Usage

``` r
layer_colours(x, palette, grid, name)
```

## Arguments

- x:

  Values to colour.

- palette:

  The list of values.

- grid:

  Values on the plate.

- name:

  Name of the layer.

## Value

Character vector of colours, `NA` for none.

# Rows of the List of a Layer

The list under the plate map has a row for each code of the wells open
to the layer: `X1` and its value. A code whose wells have different
values, and every code with `replicates = FALSE`, has a row for each
well, so that nothing is made equal unseen. The samples come first, then
the quality controls, the standards and the other wells, each by number.

## Usage

``` r
layer_rows(values, layout, name, replicates = TRUE)

layer_context(rows, layout, others)
```

## Arguments

- values:

  Character matrix of the values of the layer.

- layout:

  Character matrix of well codes.

- name:

  Name of the layer.

- replicates:

  Whether the wells of one code share a row.

- rows:

  Result of `layer_rows()`.

- others:

  Named list of the values of the other layers (see
  [`layer_grid()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_layers.md)).

## Value

`layer_rows()`: a data frame with the `code`, the `wells` (their names
separated by spaces) and the `value` (`NA` for none). `layer_context()`:
a data frame with a column of texts for each of `others`, the values in
the wells of the row; different ones separated by a slash.

# List of the Values of a Layer, One Row per Sample or Well

List of the Values of a Layer, One Row per Sample or Well

## Usage

``` r
layer_list_ui(rows, context, name, lang)
```

## Arguments

- rows:

  Data frame with `code`, `wells` (see
  [`layer_rows()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/layer_rows.md)),
  `text` and `refused`, whether the text is not a value of the layer.

- context:

  Data frame with the values of the other layers.

- name:

  Name of the layer.

- lang:

  Language code.

## Value

A table with a text field in each row.

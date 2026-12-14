# Layers of the Template (Modules)

Each layer (see
[plate_layers](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_layers.md))
has a sub-tab with its own plate map. The user types the values (a list,
one per line, can be pasted), selects wells and clicks a value, or
places the whole list on the samples in the order of filling. The values
reach all the replicates of a sample unless this is unticked. The same
values can be typed, or pasted as a column of a spreadsheet, in the list
under the map (see
[`layer_rows()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/layer_rows.md)),
next to what the other layers say of the sample. The sub-tab of the
optical densities takes the grid pasted from the plate reader and passes
the filled plate to the Data import step.

## Usage

``` r
new_layer(name, custom = FALSE)

mod_layer_ui(id, lang, name, custom = FALSE)

mod_layer_server(
  id,
  lang,
  layer,
  layout,
  by,
  others = function() list(),
  on_delete = NULL
)

mod_od_ui(id, lang)

mod_od_server(id, lang, layer, layout, table, on_transfer)
```

## Arguments

- name:

  Name of the layer (the column of the data).

- custom:

  Whether the layer was added by the user and can be deleted.

- id:

  Module id.

- lang:

  Language code.

- layer:

  Layer object, see `new_layer()`.

- layout:

  Reactive with the plate layout (character matrix of codes).

- by:

  Reactive with the filling direction.

- others:

  Reactive with the values of the other layers shown in the list: a
  named list of character matrices.

- on_delete:

  Function called when the user deletes the layer.

- table:

  Reactive with the data of the filled plate: a list of `data`,
  `problems` and `error` (`NULL` without errors).

- on_transfer:

  Function called with the data to pass on.

## Value

`new_layer()`: a list of `name`, `custom`, and the
[`shiny::reactiveVal()`](https://rdrr.io/pkg/shiny/man/reactiveVal.html)
`values` (character matrix, `NULL` at first) and `palette` (the values
typed by the user). The servers are called for their side effects on it.

## Details

The buttons and the map are those of the plate editor (see
`inst/app/www/plate-editor.js`): they send `input$edit`, a list of
`action`, `wells` and `value`. The list (see
`inst/app/www/layer-list.js`) sends the action `fill` with `rows`, each
with its `wells` and `text`; the values come back to its fields in a
message, so that it is not drawn again while the user types.

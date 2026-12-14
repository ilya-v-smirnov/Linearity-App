# Plate Map

An HTML grid of a plate with wells coloured by type. An editable map
lets the user select wells (see `inst/app/www/plate-editor.js`).

## Usage

``` r
plate_map(
  codes,
  values = NULL,
  types = NULL,
  lang = "en",
  editable = FALSE,
  colours = NULL,
  keys = NULL,
  legend = NULL,
  locked = NULL
)
```

## Arguments

- codes:

  Character matrix of well codes with row and column names (see
  [`plate_layout_codes()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_layout_codes.md)).

- values:

  Optional numeric (or character) matrix of the same shape shown under
  the codes.

- types:

  Optional character matrix of well types; by default derived from the
  codes (see
  [`classify_codes()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/classify_codes.md)).

- lang:

  Language code.

- editable:

  Whether wells can be selected.

- colours:

  Optional character matrix of fill colours (see
  [`plate_fill()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_fill.md)):
  the wells are coloured by it instead of by type, white where it is
  `NA`.

- keys:

  Optional character matrix of keys: hovering or clicking a well or a
  legend item with a key highlights all wells with that key (see
  `inst/app/www/plate-highlight.js`).

- legend:

  Optional list of legend items replacing the legend of the types.

- locked:

  Optional logical matrix: wells that cannot be selected on an editable
  map, drawn in grey. The titles of the other wells then repeat their
  values, which may not fit in the well.

## Value

A shiny tag.

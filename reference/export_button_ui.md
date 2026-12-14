# Export Button That Requires the Units of the Calibrator

Figures, tables and reports are exported only after the units of the
calibrator concentrations are chosen on the standard curve step. Until
then the button looks the same but is an action button with the id
`<id>_locked`: a click shows a message asking for the units (see
[`observe_locked_export()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/observe_locked_export.md))
instead of downloading.

## Usage

``` r
export_button_ui(id, label, icon, ready, class = "btn-primary")
```

## Arguments

- id:

  Namespaced id of the download output.

- label:

  Label of the button.

- icon:

  Name of the icon.

- ready:

  Whether the units are chosen (see
  [`units_chosen()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/units_chosen.md)).

- class:

  Bootstrap class of the colour of the button (as `btn-danger` for a PDF
  file, `btn-success` for an Excel workbook).

## Value

A download button or an action button.

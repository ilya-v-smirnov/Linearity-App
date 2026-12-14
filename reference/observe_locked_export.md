# Message on a Click of a Locked Export Button

Shows
[`analyte_modal()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/analyte_modal.md),
[`units_modal()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/units_modal.md)
or
[`background_modal()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_modal.md)
when the action button of
[`export_button_ui()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/export_button_ui.md)
is clicked, i.e. when the analyte is not given, the units of the
calibrator are not chosen or the background is unavailable.

## Usage

``` r
observe_locked_export(input, id, lang = "en", lock = function() "units")
```

## Arguments

- input:

  Input of the module.

- id:

  Id of the download output within the module.

- lang:

  Language code.

- lock:

  Function returning the reason of the lock (see
  [`export_lock()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/export_lock.md)).

## Value

Called for its side effect.

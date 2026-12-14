# Name of an Exported File

The date, the analyte and the content, joined by `_`; the characters
that a file name cannot hold are replaced by `-` and the spaces by `_`.

## Usage

``` r
export_filename(date, analyte, what, ext)
```

## Arguments

- date:

  Date of the file.

- analyte:

  The analyte, or `""` for none.

- what:

  The content, e.g. `"report_short"`.

- ext:

  Extension, without the dot.

## Value

A file name.

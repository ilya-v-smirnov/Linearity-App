# Fill Modes of the Plate Map

The ways the wells of the imported plate can be coloured that the data
allow: by well type (always), by dilution and by sample and dilution
(with dilutions), by OD, by nominal concentration and by each additional
column of the user
([`sample_columns()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/sample_columns.md)
other than `sample.name` and `sample.date`).

## Usage

``` r
plate_fill_modes(data, lang = "en")
```

## Arguments

- data:

  Validated data.

- lang:

  Language code.

## Value

Named character vector: values are the mode codes (`"type"`,
`"dilution"`, `"sample_dilution"`, `"OD"`, `"conc"`, `"column:<name>"`),
names are their labels.

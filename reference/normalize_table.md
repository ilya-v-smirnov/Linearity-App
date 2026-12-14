# Normalize a Table of Wells

Only `type` and `OD` are required. Missing `dilution` is set to 1 for
samples and QC; missing `conc` to `NA`; missing `sample.name` to `id`.
`type` values are case-insensitive: `standard`, `sample`, `QC` and the
background and control wells, with the names of the templates (see
[`type_names()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/type_names.md))
or their codes (see
[`background_roles()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_roles.md)).
Empty numeric columns are converted to numbers; empty rows at the end of
the table are dropped. The old six-column format (`sample.name`,
`sample.date`, `type`, `dilution`, `conc`, `OD`) is a special case and
needs no conversion.

## Usage

``` r
normalize_table(table)
```

## Arguments

- table:

  A data.frame read with
  [`read_table()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/read_table.md).

## Value

The normalized data.frame.

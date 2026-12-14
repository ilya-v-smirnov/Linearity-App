# Columns that Identify a Sample

`sample.name`, `sample.date` and any additional columns, i.e. all
columns except the technical ones (`well`, `type`, `dilution`, `conc`,
`OD`, the well code `id` and the legacy replicate number `rep`).

## Usage

``` r
sample_columns(data)
```

## Arguments

- data:

  Input data.

## Value

Character vector of column names.

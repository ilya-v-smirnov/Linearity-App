# Columns Identifying a Sample and Its Replicate Sets

A sample is identified by its name, date and every additional column of
the data (e.g. a plate or a preparation). A technical replicate set is a
sample at one dilution with one well code (`id`, plate format): its
wells are the replicates, whatever grouping the result summary shows.

## Usage

``` r
sample_key_columns(result)

technical_columns(result)

sample_keys(result)

technical_sets(result)
```

## Arguments

- result:

  Well-level sample results.

## Value

`sample_key_columns()`, `technical_columns()`: character vectors.
`sample_keys()`, `technical_sets()`: labels, one per well (`NULL` from
`sample_keys()` without columns identifying a sample).

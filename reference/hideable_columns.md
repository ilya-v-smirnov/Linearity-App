# Additional Columns That Can Be Hidden

The additional columns of the data (not expected by the format, see
[`sample_key_columns()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/replicate_keys.md))
are part of the identity of a sample. One with a single value for each
sample (name and date), e.g. a note on the sample, can be left out of
the tables of the result summary: the rows stay distinct. One whose
values differ within a sample (e.g. a plate) tells its rows apart and is
always shown. Columns without a value are not shown anyway and are left
out of both.

## Usage

``` r
hideable_columns(samples)
```

## Arguments

- samples:

  Replicate sets of
  [`assess_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_samples.md)
  (`samples`).

## Value

A list with `hideable` and `fixed`, character vectors of column names in
the order of the data; `NULL` without additional columns.

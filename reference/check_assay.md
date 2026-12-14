# Validate Input Data and Stop on Errors

Combines problems found while reading (attribute `problems`) with
[`validate_assay()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/validate_assay.md).
If there are errors, stops with a `lin_error` whose `problems` field
lists all problems; otherwise returns the data with all (warning)
problems in the attribute `problems`.

## Usage

``` r
check_assay(data)
```

## Arguments

- data:

  Input data (see
  [`read_assay()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/read_assay.md)).

## Value

The validated data.

## Examples

``` r
path <- system.file('extdata', 'bca_plate.xlsx', package = 'LinearityApp')
data <- check_assay(read_assay(path))
```

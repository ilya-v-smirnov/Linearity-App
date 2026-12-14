# Validate Input Data (Table Format)

Normalizes a table read with
[`read_table()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/read_table.md)
(see
[`normalize_table()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/normalize_table.md))
and validates it with
[`check_assay()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/check_assay.md).

## Usage

``` r
check_input_file(data)
```

## Arguments

- data:

  A data.frame with the raw data.

## Value

The validated data.frame.

## Examples

``` r
path <- system.file('extdata', 'griess.xlsx', package = 'LinearityApp')
data <- check_input_file(read_table(path))
```

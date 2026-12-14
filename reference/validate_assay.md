# Find All Problems in Input Data

Checks mandatory and numeric columns, values of `type`, presence of
standards and samples, dilution factors, concentrations of standards and
QC, the number of standard wells and duplicated wells. Unlike
[`check_assay()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/check_assay.md),
it does not stop at the first problem.

## Usage

``` r
validate_assay(data)
```

## Arguments

- data:

  Input data (see
  [`read_assay()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/read_assay.md)).

## Value

A list of problems (see
[`problems_table()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/problems_table.md)).

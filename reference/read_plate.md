# Read a Plate Workbook

Converts a plate workbook (see
[plate_format](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_format.md))
into the table used by the calculations: one row per well with columns
`well`, `type`, `id`, `sample.name`, `dilution`, `conc`, `OD` and sample
metadata.

## Usage

``` r
read_plate(path)
```

## Arguments

- path:

  Path to the `.xlsx` file.

## Value

A data.frame with an attribute `problems` (warnings and errors found
while reading; see
[`check_assay()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/check_assay.md)).

## Examples

``` r
path <- system.file('extdata', 'bca_plate.xlsx', package = 'LinearityApp')
head(read_plate(path))
#>   well     type id sample.name dilution conc     OD sample.date
#> 1   A1 standard S1        <NA>       NA    2 0.6522          NA
#> 2   A2 standard S1        <NA>       NA    2 0.6404          NA
#> 3   A3   sample X1          T1        5   NA 0.2230          NA
#> 4   A4   sample X1          T1        5   NA 0.2322          NA
#> 5   A5   sample X1          T1        5   NA 0.2353          NA
#> 6   B1 standard S2        <NA>       NA    1 0.3836          NA
```

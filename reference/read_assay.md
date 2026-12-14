# Read Assay Data from a File

Detects the format: a plate maps workbook (see
[plate_maps_format](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_maps_format.md)),
a plate workbook (see
[plate_format](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_format.md))
or a table (Excel or CSV) with one row per well. Tables are normalized
with
[`normalize_table()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/normalize_table.md).

## Usage

``` r
read_assay(path)
```

## Arguments

- path:

  Path to an `.xlsx` or `.csv` file.

## Value

A data.frame with an attribute `problems`; validate it with
[`check_assay()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/check_assay.md).

## Examples

``` r
read_assay(system.file('extdata', 'bca_plate.xlsx', package = 'LinearityApp'))
#>    well     type id sample.name dilution  conc     OD sample.date
#> 1    A1 standard S1        <NA>       NA 2.000 0.6522          NA
#> 2    A2 standard S1        <NA>       NA 2.000 0.6404          NA
#> 3    A3   sample X1          T1        5    NA 0.2230          NA
#> 4    A4   sample X1          T1        5    NA 0.2322          NA
#> 5    A5   sample X1          T1        5    NA 0.2353          NA
#> 6    B1 standard S2        <NA>       NA 1.000 0.3836          NA
#> 7    B2 standard S2        <NA>       NA 1.000 0.3896          NA
#> 8    B3   sample X2          T2        5    NA 0.1780          NA
#> 9    B4   sample X2          T2        5    NA 0.1854          NA
#> 10   B5   sample X2          T2        5    NA 0.1850          NA
#> 11   C1 standard S3        <NA>       NA 0.500 0.2467          NA
#> 12   C2 standard S3        <NA>       NA 0.500 0.2523          NA
#> 13   C3   sample X3          T3        5    NA 0.2324          NA
#> 14   C4   sample X3          T3        5    NA 0.2346          NA
#> 15   C5   sample X3          T3        5    NA 0.2376          NA
#> 16   D1 standard S4        <NA>       NA 0.250 0.1694          NA
#> 17   D2 standard S4        <NA>       NA 0.250 0.1752          NA
#> 18   D3   sample X4          T4        5    NA 0.2087          NA
#> 19   D4   sample X4          T4        5    NA 0.2207          NA
#> 20   D5   sample X4          T4        5    NA 0.2175          NA
#> 21   E1 standard S5        <NA>       NA 0.125 0.1241          NA
#> 22   E2 standard S5        <NA>       NA 0.125 0.1282          NA
#> 23   E3   sample X5          T1       10    NA 0.1460          NA
#> 24   E4   sample X5          T1       10    NA 0.1478          NA
#> 25   E5   sample X5          T1       10    NA 0.1564          NA
#> 26   F1 standard S6        <NA>       NA 0.063 0.1019          NA
#> 27   F2 standard S6        <NA>       NA 0.063 0.1039          NA
#> 28   F3   sample X6          T2       10    NA 0.1312          NA
#> 29   F4   sample X6          T2       10    NA 0.1343          NA
#> 30   F5   sample X6          T2       10    NA 0.1337          NA
#> 31   G1 standard S7        <NA>       NA 0.031 0.0870          NA
#> 32   G2 standard S7        <NA>       NA 0.031 0.0901          NA
#> 33   G3   sample X7          T3       10    NA 0.1615          NA
#> 34   G4   sample X7          T3       10    NA 0.1599          NA
#> 35   G5   sample X7          T3       10    NA 0.1654          NA
#> 36   H1    blank  B        <NA>       NA    NA 0.0784          NA
#> 37   H2    blank  B        <NA>       NA    NA 0.0753          NA
#> 38   H3   sample X8          T4       10    NA 0.1455          NA
#> 39   H4   sample X8          T4       10    NA 0.1463          NA
#> 40   H5   sample X8          T4       10    NA 0.1508          NA
```

# Read Data Table from File

Read Data Table from File

## Usage

``` r
read_table(path)
```

## Arguments

- path:

  Path to an `.xlsx` or `.csv` file.

## Value

A data.frame containing the imported data.

## Examples

``` r
read_table(system.file('extdata', 'bca_semicolon.csv', package = 'LinearityApp'))
#>    sample.name sample.date     type dilution  conc     OD
#> 1                       NA standard       NA 2.000 0.6522
#> 2                       NA standard       NA 1.000 0.3836
#> 3                       NA standard       NA 0.500 0.2467
#> 4                       NA standard       NA 0.250 0.1694
#> 5                       NA standard       NA 0.125 0.1241
#> 6                       NA standard       NA 0.063 0.1019
#> 7                       NA standard       NA 0.031 0.0870
#> 8                       NA    blank       NA    NA 0.0784
#> 9                       NA standard       NA 2.000 0.6404
#> 10                      NA standard       NA 1.000 0.3896
#> 11                      NA standard       NA 0.500 0.2523
#> 12                      NA standard       NA 0.250 0.1752
#> 13                      NA standard       NA 0.125 0.1282
#> 14                      NA standard       NA 0.063 0.1039
#> 15                      NA standard       NA 0.031 0.0901
#> 16                      NA    blank       NA    NA 0.0753
#> 17          T1          NA   sample        5    NA 0.2230
#> 18          T2          NA   sample        5    NA 0.1780
#> 19          T3          NA   sample        5    NA 0.2324
#> 20          T4          NA   sample        5    NA 0.2087
#> 21          T1          NA   sample       10    NA 0.1460
#> 22          T2          NA   sample       10    NA 0.1312
#> 23          T3          NA   sample       10    NA 0.1615
#> 24          T4          NA   sample       10    NA 0.1455
#> 25          T1          NA   sample        5    NA 0.2322
#> 26          T2          NA   sample        5    NA 0.1854
#> 27          T3          NA   sample        5    NA 0.2346
#> 28          T4          NA   sample        5    NA 0.2207
#> 29          T1          NA   sample       10    NA 0.1478
#> 30          T2          NA   sample       10    NA 0.1343
#> 31          T3          NA   sample       10    NA 0.1599
#> 32          T4          NA   sample       10    NA 0.1463
#> 33          T1          NA   sample        5    NA 0.2353
#> 34          T2          NA   sample        5    NA 0.1850
#> 35          T3          NA   sample        5    NA 0.2376
#> 36          T4          NA   sample        5    NA 0.2175
#> 37          T1          NA   sample       10    NA 0.1564
#> 38          T2          NA   sample       10    NA 0.1337
#> 39          T3          NA   sample       10    NA 0.1654
#> 40          T4          NA   sample       10    NA 0.1508
```

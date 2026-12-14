# Create Experiment Data Template

Create Experiment Data Template

## Usage

``` r
make_template(
  start = 100,
  step = 2,
  n.standard = 2,
  n.sample = 10,
  n.levels = 7,
  standards = c("before", "after")
)
```

## Arguments

- start:

  Highest standard concentration.

- step:

  Dilution step of the standard series (\> 1).

- n.standard:

  Number of replicate standard series.

- n.sample:

  Number of sample rows.

- n.levels:

  Number of standard concentration levels.

- standards:

  Position of the standard rows: `"before"` or `"after"` the samples.

## Value

A data.frame with columns `sample.name`, `sample.date`, `type`,
`dilution`, `conc` and `OD`. Empty cells are `NA`, so they are written
as blank cells to Excel and CSV files.

## Examples

``` r
make_template(start = 100, step = 3, n.standard = 3, n.sample = 15)
#>    sample.name sample.date     type dilution    conc OD
#> 1         <NA>        <NA> standard       NA 100.000 NA
#> 2         <NA>        <NA> standard       NA  33.300 NA
#> 3         <NA>        <NA> standard       NA  11.100 NA
#> 4         <NA>        <NA> standard       NA   3.700 NA
#> 5         <NA>        <NA> standard       NA   1.230 NA
#> 6         <NA>        <NA> standard       NA   0.412 NA
#> 7         <NA>        <NA> standard       NA   0.137 NA
#> 8         <NA>        <NA>    blank       NA      NA NA
#> 9         <NA>        <NA> standard       NA 100.000 NA
#> 10        <NA>        <NA> standard       NA  33.300 NA
#> 11        <NA>        <NA> standard       NA  11.100 NA
#> 12        <NA>        <NA> standard       NA   3.700 NA
#> 13        <NA>        <NA> standard       NA   1.230 NA
#> 14        <NA>        <NA> standard       NA   0.412 NA
#> 15        <NA>        <NA> standard       NA   0.137 NA
#> 16        <NA>        <NA>    blank       NA      NA NA
#> 17        <NA>        <NA> standard       NA 100.000 NA
#> 18        <NA>        <NA> standard       NA  33.300 NA
#> 19        <NA>        <NA> standard       NA  11.100 NA
#> 20        <NA>        <NA> standard       NA   3.700 NA
#> 21        <NA>        <NA> standard       NA   1.230 NA
#> 22        <NA>        <NA> standard       NA   0.412 NA
#> 23        <NA>        <NA> standard       NA   0.137 NA
#> 24        <NA>        <NA>    blank       NA      NA NA
#> 25        <NA>        <NA>   sample        1      NA NA
#> 26        <NA>        <NA>   sample        1      NA NA
#> 27        <NA>        <NA>   sample        1      NA NA
#> 28        <NA>        <NA>   sample        1      NA NA
#> 29        <NA>        <NA>   sample        1      NA NA
#> 30        <NA>        <NA>   sample        1      NA NA
#> 31        <NA>        <NA>   sample        1      NA NA
#> 32        <NA>        <NA>   sample        1      NA NA
#> 33        <NA>        <NA>   sample        1      NA NA
#> 34        <NA>        <NA>   sample        1      NA NA
#> 35        <NA>        <NA>   sample        1      NA NA
#> 36        <NA>        <NA>   sample        1      NA NA
#> 37        <NA>        <NA>   sample        1      NA NA
#> 38        <NA>        <NA>   sample        1      NA NA
#> 39        <NA>        <NA>   sample        1      NA NA
```

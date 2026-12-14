# Read a Semicolon- or Comma-Delimited CSV File

Semicolon-separated files are expected to use a comma as decimal
separator, comma-separated files a dot. Semicolon-separated files with
decimal dots are recognised as well: the decimal separator that gives
more numeric columns is used.

## Usage

``` r
read_csv_auto(path)
```

## Arguments

- path:

  File path.

## Value

A data.frame.

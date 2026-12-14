# Drop Empty Rows at the End of a Table

Spreadsheets exported to CSV often end with rows of empty cells. Empty
rows inside the table are kept, so that row numbers in messages match
the file.

## Usage

``` r
drop_trailing_empty_rows(table)
```

## Arguments

- table:

  A data.frame.

## Value

The data.frame without trailing rows of `NA` or blank cells.

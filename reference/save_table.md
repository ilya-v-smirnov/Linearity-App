# Save a Table as Excel or CSV File

Save a Table as Excel or CSV File

## Usage

``` r
save_table(X, file, filetype = "xlsx", dialect = "comma")
```

## Arguments

- X:

  A data.frame.

- file:

  Output path.

- filetype:

  `"xlsx"` or `"csv"`.

- dialect:

  CSV dialect, see
  [`save_csv()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/save_csv.md).

## Value

Called for its side effect.

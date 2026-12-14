# Legend of the Short Column Names

Only the short names present in a table are explained; `sample` and
`date` need no explanation.

## Usage

``` r
abbreviations_table(columns, lang = "en")

abbreviations_text(columns, lang = "en")

abbreviations_ui(columns, lang = "en")
```

## Arguments

- columns:

  Column names of the table(s).

- lang:

  Language code.

## Value

`abbreviations_table()`: a data.frame with the name and its meaning,
`NULL` for none. `abbreviations_text()`: one string, empty for none.
`abbreviations_ui()`: a shiny tag, `NULL` for none.

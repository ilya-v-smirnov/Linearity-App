# Rows of a Drawn Table

The header and the rows `from` to `to` of the body of a table drawn by
[`flextable::gen_grob()`](https://davidgohel.github.io/flextable/reference/gen_grob.html)
(with one header row and no merged cells across the rows chosen), as a
table of their own: the cells are not drawn again.

## Usage

``` r
pdf_table_rows(grob, from, to)
```

## Arguments

- grob:

  A `flextableGrob` with `fit = "fixed"`.

- from, to:

  First and last row of the body.

## Value

A `flextableGrob`.

# Values Typed for a Layer

One value per line or per cell of a range copied from a spreadsheet; the
dilutions also separated by spaces or semicolons. A dilution is a
factor: `10`, `2.5`, `2,5`, or `1:10` and `1/10`, which are read as 10.
A date written as `3.12.2026`, `2026-12-03` or the number Excel stores
becomes `03.12.2026`; other texts are kept, a number alone is refused.
`X` is refused: in the template it marks a cell to be filled in.

## Usage

``` r
parse_layer_values(text, name)

clean_layer_values(x, name)

clean_dates(x)
```

## Arguments

- text:

  Text typed or pasted.

- name:

  Name of the layer.

- x:

  Character vector of single values.

## Value

`parse_layer_values()`: a list of `values`, distinct and in the order
given, and `bad`, the values refused. `clean_layer_values()`: the values
in the form in which they are kept, `NA` for those refused and the empty
ones.

# Concentrations of the Standard Typed by the User

Numbers separated by spaces, commas or semicolons, in the order of the
levels (`S1`, `S2`, ...). The decimal mark is the point: a comma always
separates, and a text such as `2,5 1,25`, where it is evidently a
decimal mark, is refused.

## Usage

``` r
parse_standard_values(text)

format_standard_values(x)
```

## Arguments

- text:

  Text typed or pasted.

- x:

  Numeric vector.

## Value

`parse_standard_values()`: numeric vector, not rounded.
`format_standard_values()`: the text of the values.

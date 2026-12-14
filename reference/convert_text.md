# Numbers Read as Text, Labels Kept

A column of a grid is numeric when every value is written as the number
itself. A label made of digits (`001`, `1.10`) is not a number: the
column stays text. The long fractions with which Excel stores a number
(`1.1000000000000001`) are shortened in either case.

## Usage

``` r
convert_text(x)
```

## Arguments

- x:

  Character vector.

## Value

An integer, numeric or character vector.

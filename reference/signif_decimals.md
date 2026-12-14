# Decimals Shown for a Number of Significant Digits

Decimals Shown for a Number of Significant Digits

## Usage

``` r
signif_decimals(x, digits)
```

## Arguments

- x:

  Numeric vector, already rounded to the significant digits.

- digits:

  Significant digits.

## Value

Integer vector: the decimals that show the significant digits, trailing
zeros included (`0.1000` for four); 0 for numbers with more integer
digits.

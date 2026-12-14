# Where a Standard Level Not Accepted Lies

For an accepted calibration: a level inside the accepted range says
whether its wells were in the fit (the range is not narrowed by it); a
level beyond it says where the range ends.

## Usage

``` r
level_position_text(result, i, lang)
```

## Arguments

- result:

  Output of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- i:

  Row of `result$quality$standards`.

- lang:

  Language code.

## Value

One sentence, or `NULL`.

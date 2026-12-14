# Bias of the Back-Calculated Standard Wells

The signed bias (%) of every well of the fit with a back-calculated
concentration and of every well excluded by the user, back-calculated
through the same curve. A well without a back-calculated concentration
is left out.

## Usage

``` r
bias_points(result)
```

## Arguments

- result:

  Output of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

## Value

A data.frame with `key`, `conc`, `bias` and `excluded`.

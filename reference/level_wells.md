# Wells of a Standard Level

The wells of the fit, with their back-calculated concentration and bias,
then the wells lost before the fit (excluded by the user, without an OD,
left out as OD \<= blank).

## Usage

``` r
level_wells(result, i)
```

## Arguments

- result:

  Output of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- i:

  Row of `result$quality$standards`.

## Value

A data.frame with `key`, `OD` (background-subtracted), `calc`, `bias`
(%), `fit` (`TRUE` for the wells of the fit), `reason` and `comment`
(why a well has no back-calculated concentration: see `lost` of
[`assess_standards()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_standards.md)).

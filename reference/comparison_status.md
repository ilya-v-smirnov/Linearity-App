# Why a Compared Model Is Not Fitted

Why a Compared Model Is Not Fitted

## Usage

``` r
comparison_status(cmp, lang)
```

## Arguments

- cmp:

  Output of
  [`compare_models()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/compare_models.md).

- lang:

  Language code.

## Value

Character vector, one text per model: empty for the fitted models,
otherwise the reason (too few standard levels, with the numbers
available and required, a fit that did not converge, coefficients that
cannot be estimated or a fit that failed).

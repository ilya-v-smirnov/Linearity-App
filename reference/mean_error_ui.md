# Mean Absolute Error of the Back-Calculated Standards

The same statistic as in the comparison of models (see
[`compare_models()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/compare_models.md)),
over the wells of the fit. Descriptive, not coloured: the allowed bias
applies to the mean of each level, not to this mean over all wells.

## Usage

``` r
mean_error_ui(fit, lang = "en")
```

## Arguments

- fit:

  A `lin_fit` object.

- lang:

  Language code.

## Value

A shiny tag, or `NULL` when the error cannot be computed.

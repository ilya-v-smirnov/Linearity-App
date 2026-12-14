# Lack-of-Fit Test of the Standard Curve

The p-value of the lack-of-fit F test (see
[`lack_of_fit()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/lack_of_fit.md))
with zones: up to 0.05 (red, the model does not describe the standards),
up to 0.10 (orange, borderline) and above 0.10 (green). When the test
cannot be done, the line says why (no replicates, too few levels for the
model, or zero variance within the levels).

## Usage

``` r
lof_ui(lof, lang = "en")
```

## Arguments

- lof:

  Output of
  [`lack_of_fit()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/lack_of_fit.md).

- lang:

  Language code.

## Value

A shiny tag.

# Verdict Lines of a Quality Assessment

Verdict Lines of a Quality Assessment

## Usage

``` r
quality_summary(result, lang = "en", sample_warnings = NULL)
```

## Arguments

- result:

  Output of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- lang:

  Language code.

- sample_warnings:

  Warnings of the samples (list of messages, see
  [`assess_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_samples.md))
  that replace those of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md);
  `NULL` keeps the warnings of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

## Value

A list with `title`, `range`, `levels`, `reasons` and `warnings`
(character).

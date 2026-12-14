# Status of a Standard Level as Text

What the criteria found at one level: the criterion failed (bias, CV or
both) with the value and the limit, a lost replicate, an incomplete
back-calculation, a level outside the monotonic interval, without wells
in the fit, a single well not accepted, a level accepted by its bias
alone after a documented exclusion, or the values of a level passed.

## Usage

``` r
level_status_text(result, i, lang)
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

One string, beginning with the name of the level.

# Individual Standard Points for Display

The standards used in the fit with their back-calculated concentrations,
and in their places the points excluded by the user (without a
back-calculated concentration, in grey for tables rendered as HTML; the
reason is in the wells deviating from the plan), sorted by decreasing
concentration, then in the order of the plate: an exclusion does not
move a row. A point deviates from the acceptance criteria if its bias
exceeds the bias limit of its level in the standards table (`std_bias`,
`std_bias_edge` at the boundary calibrators, see
[`assess_standards()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_standards.md)).

## Usage

``` r
standard_points_table(result, lang = "en", highlight = FALSE)
```

## Arguments

- result:

  Output of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- lang:

  Language code.

- highlight:

  If `TRUE`, the biases of deviating points are wrapped in
  `<span class="crit-fail">`, for tables rendered as HTML.

## Value

A data.frame with translated column names: level name, position, nominal
concentration, OD as measured and after the background correction,
back-calculated concentration, bias (%) and absolute error
(back-calculated minus nominal); when some points have a signal at or
below the background, a column marking them.

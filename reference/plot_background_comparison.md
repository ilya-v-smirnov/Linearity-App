# Plot of the Comparison of the Background Roles

Every well of every background role on the plate (spread as by a jitter,
see
[`comparison_points()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/comparison_points.md)),
the mean and SD of the wells in the test (wells of roles not compared
are open), and a bracket with stars over each pair of roles that differ
significantly (Tukey's HSD, see
[`background_comparison()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_comparison.md)).
Wells excluded by the user are red crosses. A click on a well excludes
or restores it.

## Usage

``` r
plot_background_comparison(cmp, lang = "en")
```

## Arguments

- cmp:

  See
  [`background_comparison()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_comparison.md).

- lang:

  Language code.

## Value

A ggplot2 object, or `NULL` without a comparison or without any OD.

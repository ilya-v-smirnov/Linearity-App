# Plot of Dilution Linearity

Deviation of the mean at each dilution from the mean over all dilutions
of a sample, with the allowed deviation shaded. Each sample has its own
colour (see
[`dilution_palette()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/dilution_palette.md));
the lines of the samples whose dilutions do not agree are dashed, also
in the legend of the samples.

## Usage

``` r
plot_dilution_linearity(
  dilution,
  criteria = qc_criteria(),
  lang = "en",
  hide = NULL
)
```

## Arguments

- dilution:

  `dilution` element of
  [`assess_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_samples.md).

- criteria:

  See
  [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md).

- lang:

  Language code.

- hide:

  Columns left out of the labels of the samples (see
  [`sample_figure_data()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/sample_figure_data.md)).

## Value

A ggplot2 object.

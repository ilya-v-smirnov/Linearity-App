# Figure of the Sample Groups

Three panels sharing the groups (one row per row of the summary):
concentrations of the wells with the mean and SD, CV of the replicates
against the limit, and the number of wells by quantification status.
Wells used in the result are filled dots; the others are hollow, as
circles on the axis or as triangles at its edge (see
[`sample_axis()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/sample_axis.md)).

## Usage

``` r
plot_sample_groups(figure, lang = "en")
```

## Arguments

- figure:

  Output of
  [`sample_figure_data()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/sample_figure_data.md).

- lang:

  Language code.

## Value

A plot from
[`cowplot::plot_grid()`](https://wilkelab.org/cowplot/reference/plot_grid.html).

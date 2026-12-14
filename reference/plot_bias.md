# Bias of the Back-Calculated Standards vs. Concentration

Where the curve over- or underestimates: the signed bias (%) of every
well of the fit with a back-calculated concentration (grey points,
circled in red beyond the limit of their level; the wells excluded by
the user, back-calculated through the curve, as red crosses, see
[`bias_points()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/bias_points.md)),
the mean bias of each level (diamonds: green when the level is accepted,
red when its mean bias exceeds the limit, white with a red outline when
it is rejected for another reason; "CV" above a rejected level whose CV
exceeds the limit) and the limits applied to the levels (dashed: the
allowed bias, wider at the boundary calibrators). Every level of the
plate plan stays on the concentration axis: a level without a
back-calculated well has no bias to show, so it is labelled at the
bottom of the panel with its count against the plan ("0/2 calculated")
rather than placed on the line of zero bias. The concentration axis is
the same as on the standard curve (see
[`conc_axis()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/conc_axis.md)),
extended to the levels of the plan.

## Usage

``` r
plot_bias(result, xtitle = "", lang = "en")
```

## Arguments

- result:

  Output of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- xtitle:

  Title of the concentration axis.

- lang:

  Language of the axis title and the labels.

## Value

A ggplot2 object; without any back-calculated well, a panel that says
the bias is unavailable.

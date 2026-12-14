# Helpers of the Plate Map Fill

`fill_shade()`: a colour of a sequential scale of hue `hue` (`NA`: grey)
at the position `t` in 0..1 (light to dark; dark text stays readable).
`fill_od_colour()`: the OD scale, from white. `fill_hues()`: `n`
distinct hues, neighbours far apart (golden angle).
`fill_log_position()`: positions of positive values on a log scale.
`fill_levels_legend()`: one item per value (at most 8), else a scale
from the lowest to the highest value. `fill_scale_legend()`: steps of a
scale between two labels. `fill_legend_item()`: an item, highlighting
the wells of `key`. `fill_signif()`: each number with three significant
digits, as the plate map shows OD (`3.1`, not `3.100`).

## Usage

``` r
fill_signif(x)

fill_shade(hue, t)

fill_od_colour(t)

fill_hues(n)

fill_log_position(x, high_is_dark = TRUE)

fill_levels_legend(x, colour, text, lang)

fill_scale_legend(colours, low, high)

fill_legend_item(colour, label, key = NULL)
```

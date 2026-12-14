# Statistic of the Standard Curve as Large Text

A line such as `R2 = 0.9942`, the value coloured by its zone: `poor`
(red), `fair` (orange) or `good` (green); `NA` leaves it uncoloured. The
verdict is shown as a tooltip.

## Usage

``` r
curve_stat_ui(label, value, zone = NA, verdict = NULL)
```

## Arguments

- label:

  Label before the value (tags or text).

- value:

  Formatted value.

- zone:

  Zone of the value: `"poor"`, `"fair"`, `"good"` or `NA`.

- verdict:

  Text of the tooltip, or `NULL`.

## Value

A shiny tag.

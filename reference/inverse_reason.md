# Why an OD Has No Back-Calculated Concentration

Codes (translated with the prefix `backcalc.`):

## Usage

``` r
inverse_reason(fit, od)
```

## Arguments

- fit:

  A `lin_fit` object.

- od:

  Background-subtracted ODs.

## Value

Character vector: a code where
[`inverse_fun()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/inverse_fun.md)
gives `NA`, `NA` where it gives a concentration.

## Details

- `missing`: no OD;

- `od_le_blank`: OD \<= 0 on log scales (no logarithm);

- `flat`: the line is horizontal;

- `beyond_vertex`: the OD lies beyond the vertex of the parabola;

- `non_monotonic`: the parabola turns inside the working interval, so
  the concentration is ambiguous (see
  [`quad_vertex()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/quad_vertex.md));

- `outside_asymptotes`: the OD lies outside the asymptotes of the
  logistic curve;

- `no_solution`: any other failure.

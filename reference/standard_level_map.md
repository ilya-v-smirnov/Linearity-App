# IDs of the Standard Levels of the Plate Plan

The standard levels of the plan are named `S1`, `S2`, ... from the
highest to the lowest concentration. The map is made from every standard
well of the plan, whether it has an OD, is excluded or is in the fit, so
that a level keeps its ID in every table, plot and message when other
levels are lost.

## Usage

``` r
standard_level_map(conc)
```

## Arguments

- conc:

  Nominal concentrations of all standard wells of the plan (`NA` are
  ignored).

## Value

A data.frame with `conc` (each level once, from the highest) and `id`.

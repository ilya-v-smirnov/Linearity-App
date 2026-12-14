# Exploratory Values Beyond the Sample Result

Exploratory Values Beyond the Sample Result

## Usage

``` r
has_estimates(result)
```

## Arguments

- result:

  Well-level sample results.

## Value

`TRUE` when a well has a value in `conc.est` and none in `conc` (an
extrapolated or a substituted value, or a value of a calibration not
accepted, see
[`well_values()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/well_values.md)).

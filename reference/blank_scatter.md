# Background Wells Against the Lowest Calibrator

Observed values: the range of the background wells used (maximum minus
minimum OD, with two wells or more) and the net signal of the lowest
standard level by concentration (its mean OD as measured minus the value
subtracted). The lowest level is not taken for a validated LLOQ.

## Usage

``` r
blank_scatter(od, value, standards)
```

## Arguments

- od:

  ODs of the background wells used.

- value:

  Value subtracted.

- standards:

  All standard wells of the plan as measured, with `conc` and `OD` (`NA`
  where it is missing: the IDs of the levels come from all of them).

## Value

A list with `range` (`NA` with a single well), `conc` and `level`
(concentration and name of the lowest standard level, see
[`standard_names()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/standard_names.md)),
`signal`, `direction` (`"increasing"`, `"decreasing"`, or `NA` with a
single level or equal means), `reason` (one of the findings above,
`NULL` for none) and `warn` (a finding); `NULL` without background wells
or without standards.

## Details

Two findings, only for a calibration whose signal increases with the
concentration (judged from the standards as measured: the mean OD of the
highest level above that of the lowest one), where the comparison makes
sense; on a decreasing calibration (e.g. a competitive ELISA) the lowest
concentration gives the highest signal and nothing is concluded:

- `"signal_at_background"`: the net signal of the lowest calibrator is
  zero or negative (with any number of background wells);

- `"range_exceeds_signal"`: the net signal is positive, but the range of
  the background wells exceeds it.

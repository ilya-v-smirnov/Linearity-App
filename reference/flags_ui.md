# Infographic of the Flags of the Sample Wells

Shown above the result table: a bar of the sample wells split by flag,
in the order of the concentration (OD at or below the blank, below the
lowest calibrator, quantified, above the highest calibrator, then the
wells without a solution or OD), and a tile with the number and share of
the wells of each flag. Above the highest calibrator is blue, below the
lowest one orange, as in the result table. The tiles of the four main
flags are always shown, the others only when they occur.

## Usage

``` r
flags_ui(flags, lang = "en")
```

## Arguments

- flags:

  Flag codes of the sample wells (see
  [FLAGS](https://ilya-v-smirnov.github.io/Linearity-App/reference/FLAGS.md)).

- lang:

  Language code.

## Value

A shiny tag, or `NULL` when there are no sample wells.

## Details

The flags of the wells depend on the OD and the calibration range only,
not on the extrapolation or the zero concentration of the out-of-range
samples (see
[`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md)),
so the infographic does not change with these options.

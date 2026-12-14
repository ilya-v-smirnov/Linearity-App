# Counts of Sample Wells by Quantification Status

Counts of Sample Wells by Quantification Status

## Usage

``` r
quantification_counts(flags)
```

## Arguments

- flags:

  Flags of the sample wells (see
  [FLAGS](https://ilya-v-smirnov.github.io/Linearity-App/reference/FLAGS.md));
  combined flags (`"High CV; OK"`) are not expected here.

## Value

A named integer vector in the display order: `od_le_nc`, `below`, `ok`,
`above`, `other` (no solution, missing OD).

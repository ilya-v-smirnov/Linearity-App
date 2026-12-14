# Values of Sample Wells

Keeps the value for the sample result apart from the full exploratory
set:

## Usage

``` r
well_values(
  conc,
  lower,
  upper,
  flag,
  at_blank,
  extrapolate = character(0),
  substitute = NULL,
  accepted = TRUE,
  below_lod = NULL,
  dilution = 1
)
```

## Arguments

- conc, lower, upper:

  Dilution-corrected concentrations and intervals from the inverse of
  the curve.

- flag:

  Flags from
  [`classify_wells()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/classify_wells.md).

- at_blank:

  Logical: the signal is at or below the background.

- extrapolate:

  See
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- substitute:

  The substituted concentration in the well (see
  [`substitution_methods()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/substitution_methods.md)),
  or `NULL` for none.

- accepted:

  Whether the calibration is accepted. Without it the wells placed
  against the range get the flag `"Range not accepted"`.

- below_lod:

  Logical: the signal lies below that of the LOD; `NULL` without a LOD.

- dilution:

  Dilution factors, for the substituted value.

## Value

A data.frame with `conc`, `conc.est`, `conc.lower`, `conc.upper`, `flag`
and `value.source` (see
[`value_sources()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/value_sources.md)).

## Details

- `conc`: an interpolated value within the range of an accepted
  calibration, the only value used for the sample result;

- `conc.est`: every value of the well, for exploration: the value in
  `conc`, an extrapolated or a substituted value (when the options ask
  for them), or any value of a rejected calibration. Its origin is in
  `value.source`.

With a limit of detection (`below_lod`), the extrapolation below the
range stops at it: the wells below the LOD get only the substituted
value. Without it the substitution applies to the wells whose signal is
at or below the background.

The interval belongs to the value of the well; a substituted value is
not estimated from the curve and has none, nor does a value whose
interval is too wide to inform (see
[`wide_interval()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/wide_interval.md)).

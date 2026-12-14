# Result Flags

Status codes assigned to wells: the Range status (`RS`) of a sample
well, its position against the accepted range or the reason why it
cannot be determined. Only sample wells flagged `"OK"` have a value in
`conc`; `conc.est` holds every value of the well (see
[`well_values()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/well_values.md)).
The codes are stored in English; use
[`translate_flags()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/translate_flags.md)
for display.

## Usage

``` r
FLAGS
```

## Details

- `ok` (`"OK"`): the OD lies within the calibration range.

- `below` (`"< LLOQ"`): below the lowest standard used in the fit.

- `above` (`"> ULOQ"`): above the highest standard used in the fit.

- `od_le_nc` (`"OD <= blank"`): background-subtracted OD is zero or
  negative.

- `no_solution` (`"No solution"`): the OD cannot be reached by the
  curve.

- `missing` (`"Missing OD"`): the OD value is empty.

- `excluded` (`"Excluded"`): a standard point excluded by the user.

- `no_background` (`"Background unavailable"`): background subtraction
  was chosen, but no well of the chosen roles is usable; no well gets a
  concentration until a background well is restored or "no background
  subtraction" is chosen (see
  [`background_summary()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_summary.md)).

- `no_range` (`"Range not accepted"`): the calibration is rejected, so
  the sample well has no accepted range to be placed in.

Flags of replicate groups (see
[`assess_run()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_run.md)):

- `high_cv` (`"High CV"`): the CV of replicates exceeds the limit.

- `nonlinear` (`"Dilution non-linear"`): the dilutions of the sample do
  not agree.

The codes `"< LLOQ"` and `"> ULOQ"` are kept for compatibility: the
limits are the lowest and highest accepted calibrators of the plate (see
[`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md),
argument `range`), not the limits set by a method; the app shows them as
below the lowest and above the highest calibrator.

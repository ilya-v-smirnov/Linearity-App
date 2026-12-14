# Classify Wells by Signal, Inverse and Calibration Range

Three separate properties of each well, from which the flag follows:

## Usage

``` r
classify_wells(fit, od, conc, conc_range, at_blank = "range")
```

## Arguments

- fit:

  A `lin_fit` object.

- od:

  Background-subtracted ODs.

- conc:

  Concentrations from the inverse of the curve (before the dilution
  correction), see
  [`inverse_predict_ci()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/inverse_predict_ci.md).

- conc_range:

  Quantification range (LLOQ, ULOQ).

- at_blank:

  Rule for a signal at or below the background (see
  [`blank_rules()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/blank_rules.md)).

## Value

A data.frame with `at.blank`, `inverse`, `range` and `flag`.

## Details

- `at.blank`: the background-subtracted OD is zero or negative (a fact
  about the signal; by itself it does not remove the concentration);

- `inverse`: why the curve gives no concentration (see
  [`inverse_reason()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/inverse_reason.md)),
  `NA` when it gives one; with the rule `"exclude"` (or on log10 scales)
  a signal at or below the background has none (`"od_le_blank"`);

- `range`: `"below"`, `"within"` or `"above"` the calibration range,
  `NA` without a concentration.

The flag: `"Missing OD"` without an OD; `"OD <= blank"` when the signal
at or below the background has no inverse; `"No solution"` for the other
failures of the inverse; otherwise `"< LLOQ"`, `"OK"` or `"> ULOQ"`. The
range is never overwritten by the signal.

# Effect of Excluded Standard Points

Compares the calibration fitted on all standards (original) with the
calibration refitted without the points excluded by the user: the
coefficients, the back-calculated concentrations of every standard and
the errors of back-calculation.

## Usage

``` r
exclusion_effect(
  original,
  refit,
  standards,
  excluded,
  criteria = qc_criteria(),
  levels = standards$conc,
  wells = NULL,
  assessed = NULL
)
```

## Arguments

- original:

  Fit on all standards (`lin_fit`).

- refit:

  Fit without the excluded points (`lin_fit`).

- standards:

  Background-subtracted standards of the original fit with `.key`,
  `conc` and `OD`.

- excluded:

  Keys of the points excluded by the user.

- criteria:

  See
  [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md).

- levels:

  The IDs of the standard levels of the plan (see
  [`standard_level_map()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/standard_level_map.md)),
  or the concentrations of all standard wells of the plan.

- wells:

  All standard wells of the run, as `wells` of
  [`assess_standards()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_standards.md)
  (with `lost = "excluded"` for the points excluded by the user); by
  default the wells of `standards`. The original model is assessed on
  them without the exclusions by the user.

- assessed:

  The standards table of the refitted calibration (output of
  [`assess_standards()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_standards.md)),
  so that its limits and its levels accepted are those shown; by default
  assessed on `wells`.

## Value

A list with `coefs` (`coef`, `original`, `refitted`), `back_calc`
(`standard`: level name, `key`: position, `conc`, `OD`, `excluded`,
`calc.original`, `calc.refitted`, `error.original`, `error.refitted`;
errors in %) and `summary` (`statistic`: `mean_error`, `max_error`,
`n_wells_within`, `n_levels_accepted`; `original`, `refitted`; `n_total`
for the counts: the wells of the fit, the levels of the run; `n_needed`:
the levels required).

## Details

The summary tells the wells from the levels. A well is within its
individual bias limit if the relative error of its back-calculated
concentration is within the bias limit of its level in the standards
table (`std_bias`, `std_bias_edge` at the boundary calibrators, see
[`assess_standards()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_standards.md):
by default the limits of the plate plan, the same for both models); the
errors and this count use the wells of each fit: all standards for the
original model, the kept ones for the refitted model. A calibrator level
is accepted by the rules of the standards table (the bias of its mean
and the CV of its replicates, see
[`assess_standards()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_standards.md)),
and the levels are counted against the number required for the
calibration (see
[`calibration_acceptance()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calibration_acceptance.md)):
an exclusion may lower the errors of the wells left without changing the
levels accepted.

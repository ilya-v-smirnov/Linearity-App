# Acceptance of the Calibration

The calibration is accepted if at least `min_fraction` of all standard
levels of the run, and at least `min_levels` levels, are accepted. The
CV of a level with a single result (a singlet, or a replicate left
alone) cannot be assessed: when fewer than `min_levels` accepted levels
have an assessed CV, the calibration is accepted with this exception
(`status = "accepted_no_cv"`).

## Usage

``` r
calibration_acceptance(standards, criteria = qc_criteria())
```

## Arguments

- standards:

  Output of
  [`assess_standards()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_standards.md)
  with all levels of the run.

- criteria:

  See
  [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md).

## Value

A list with `n_levels`, `n_pass`, `n_needed`, `accepted`, `n_no_cv`
(accepted levels whose CV cannot be assessed), `n_cv` (accepted levels
with an assessed CV), `n_cv_needed` (`min_levels`), `status`
(`"accepted"`, `"accepted_no_cv"` or `"rejected"`), `lloq` and `uloq`
(lowest and highest accepted level, `NA` if none).

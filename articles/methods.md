# Methods and acceptance criteria

How Linearity App calculates the concentrations and judges a run. The
steps of the app are described in the [User
guide](https://ilya-v-smirnov.github.io/Linearity-App/articles/user-guide.md).

## Background

The background is the arithmetic mean OD of the wells of the chosen
roles, whatever the sign of the values. It is subtracted from every
well.

Wash-buffer blank, chromogen blank, blank sample and zero calibrator are
separate roles, and none of them is a calibrator of the fit. By default
the wash-buffer blank is subtracted or, without it, the zero calibrator.
The chromogen blank and the blank sample are subtracted only when
chosen. Negative controls (`NC`) are subtracted by default only when the
plate has neither blanks nor zero calibrators, as in files of earlier
versions.

If the chosen background has no usable wells, the run is not assessed
and no concentrations are calculated. The app does not silently go on
without a correction.

**Signal at or below the background.** On log–log scales such an OD has
no inverse. On the original OD scale the rule is chosen: *by the
calibration range* (the OD is inverted like any other) or *not
reportable* (the calibrator is left out of the fit, the sample gets no
concentration). The same rule applies to calibrators, QC and samples.

## Calibration models

`C` is the concentration and `OD` the background-subtracted signal.

| Model (code) | Equation | Scales of the fit |
|----|----|----|
| Linear (`LIN`) | OD = a + b·C | original |
| Quadratic (`QUAD`) | OD = a + b·C + c·C² | original |
| Log–log linear (`LRM`) | log10(OD) = a + b·log10(C) | log10 C, log10 OD |
| Log–log quadratic (`QRM`) | log10(OD) = a + b·log10(C) + c·\[log10(C)\]² | log10 C, log10 OD |
| Four-parameter logistic (`4PL`) | OD = d + (a − d) / (1 + (C/c)^(b)) | log C, linear OD |
| Five-parameter logistic (`5PL`) | OD = d + (a − d) / (1 + (C/c)^(b))^(g) | log C, linear OD |

The intercept of the linear model is estimated freely.

**Logistic parameters.** `a` is the response at zero concentration, `d`
at infinite concentration, `b` the slope factor and `g` the asymmetry.
In the 4PL, `c` is the concentration at the midpoint of the response,
(a + d) / 2: the EC50. In the 5PL, `c` is a scale parameter and equals
the EC50 only when g = 1. The app therefore reports the concentration at
the midpoint, C50 = c · (2^(1/g) − 1)^(1/b), as a separate coefficient
with its confidence interval.

Logistic models are fitted by the Levenberg–Marquardt algorithm (package
`minpack.lm`) from several starting points. The fits are compared with
other software in [Validation of the
calculations](https://ilya-v-smirnov.github.io/Linearity-App/articles/validation.md).

The 5PL has its asymmetry on one side only, and `g` is not fitted below
0.05. Some programs, such as `drc` by default, use the mirrored form,
which is a different curve.

**Quadratic curves that turn.** A quadratic curve turns at C\* = −b /
(2c) (for the log–log model, on the log10 scale of the concentration).
If this point lies inside the range of the standards, one OD matches two
concentrations and none is calculated. A monotonic interval set by the
user limits the inversion and the quantification range to one branch.

## Weighting

| Weighting | Assumes |
|----|----|
| none | constant SD of the OD |
| 1/y, 1/x | variance proportional to the signal or the concentration |
| 1/y², 1/x² | constant CV |
| 1/y^(θ) | variance function; θ is estimated from the replicates of the standards |

For the linear, quadratic and logistic models, 1/y² or 1/y^(θ) is
recommended when the scatter grows with the signal. For the log–log
models the weights are converted to the scale of log10(OD), so 1/y²
gives equal weights there.

## Comparison of models

All models are fitted, with the chosen weighting, to the same
calibration wells. The table shows AIC and BIC on the OD scale, R², the
errors of the back-calculated standards, the lack-of-fit test and the
number of accepted levels.

The log–log models leave out wells with OD ≤ blank. When the models use
different wells, their AIC values are not comparable, so no model is
marked as having the lowest AIC.

## Concentrations and confidence intervals

The fitted curve is inverted at the OD of each well, and the result is
multiplied by the dilution factor. The 95 % confidence interval (delta
method) covers the uncertainty of the curve and of a single OD
measurement.

An interval whose limits differ by a larger ratio than the highest and
the lowest standards is left empty: it does not locate the
concentration.

A concentration is reported only within the quantification range of the
run. Other wells are flagged.

## Non-detects

These options belong to the exploration mode. Their values are shown in
`C.est` and never enter the sample result.

- **Fixed value** (0 by default): given to the wells with OD ≤ blank.
- **From the limit of detection (LOD)**: LOD/√2 for data of moderate
  skewness or LOD/2 for highly skewed data (Hornung and Reed, 1990),
  given to the wells below the LOD. The extrapolation below the lowest
  calibrator then stops at the LOD.

The LOD is either *known* for the method or *experimental*: the
concentration at 3 SD of at least three background wells of the run. The
experimental LOD is an estimate of this run, not a validated limit.

Substituted values are concentrations in the well, multiplied by the
dilution factor. They do not enter the precision and the dilution
linearity of the exploratory values: a constant has no spread. On a
decreasing curve (competitive assays) nothing is substituted.

## Acceptance criteria

The defaults follow ICH M10 (2022) for ligand binding assays. The type
of analysis chosen on the Data import step switches to the colorimetric
or to custom criteria.

| Check | LBA (ICH M10) | Colorimetric assay |
|----|----|----|
| Standards: bias of the mean back-calculated concentration of a level | ±20 % (±25 % at the boundary calibrators) | ±15 % (±20 %) |
| Standards: CV of the back-calculated replicates | ≤ 20 % (25 %) | ≤ 15 % (20 %) |
| Calibration: accepted standard levels | ≥ 75 % and ≥ 6 levels | ≥ 80 % and ≥ 5 levels |
| QC: bias of each well | ±20 % (±25 % near the boundary calibrators) | ±15 % (±20 %) |
| QC: wells within the limits | ≥ 2/3 of all and ≥ 50 % of each level | the same |
| Samples: CV of the replicates | ≤ 20 % (25 % near the boundary calibrators) | ≤ 15 % (20 %) |
| Dilution linearity: deviation from the mean over dilutions | ±20 % | ±15 % |
| Dilution linearity: CV between dilutions | ≤ 20 % | ≤ 15 % |

**Verdict.** A run is rejected if the calibration or the QC rule fails.
The replicate CV, the dilution linearity and the lack-of-fit test give
warnings.

**Boundary calibrators** are the lowest and the highest standard level
of the plate plan. They keep their limits when wells are excluded, and
so do the other levels. *Near* them means within a factor of 1.25 of the
ends of the quantification range.

**Quantification range.** By default it runs from the lowest to the
highest accepted standard level of the run. It is assessed from a single
run: the validation of the limits of the method across independent runs
is a separate step.

**Levels that lose wells.** The app counts the planned, fitted and
back-calculated wells of each level:

- a fitted well without a concentration (for example, with an OD outside
  the fitted asymptotes) makes the level *Incomplete back-calculation*,
  which is not accepted;
- a level planned in replicate that keeps one result is accepted by its
  bias only if the lost wells were excluded with a reason;
- a level planned as a single well is accepted by its bias, unless the
  criteria say otherwise.

**Samples with one usable replicate** are reported, with the precision
not assessable, or withheld, as the method says.

Other limits, such as 15 % / 20 % for chromatographic assays, can be
entered under **Custom** or passed to
[`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md)
in R.

## References

- ICH M10. *Bioanalytical Method Validation and Study Sample Analysis*.
  2022.
- Hornung RW, Reed LD. Estimation of average concentration in the
  presence of nondetectable values. *Applied Occupational and
  Environmental Hygiene*. 1990;5(1):46–51.

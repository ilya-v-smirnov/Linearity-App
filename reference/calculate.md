# Calculate Sample Concentrations

Subtracts the background, fits the calibration curve OD = f(conc) on the
standards, inverts the curve for samples and quality controls and
multiplies the result by the dilution factor. Samples outside the
calibration range are flagged and receive `NA` in `conc`; with
`explore`, `conc.est` holds every value of the wells, exploratory ones
included (see
[`well_values()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/well_values.md)).

## Usage

``` r
calculate(
  data,
  model = "LRM",
  linear = FALSE,
  weights = "none",
  exclude = NULL,
  level = 0.95,
  criteria = qc_criteria(),
  extrapolate = character(0),
  interval = NULL,
  background = NULL,
  exclude_background = NULL,
  subtract_background = NULL,
  at_blank = "range",
  explore = TRUE,
  lod = NULL,
  substitution = "none",
  fixed_value = 0
)
```

## Arguments

- data:

  Validated input data (see
  [`check_assay()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/check_assay.md)).

- model:

  Model code (see
  [`calibration_models()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calibration_models.md)).

- linear:

  For LRM and QRM: fit on untransformed values instead of log10 scales
  (as LIN and QUAD).

- weights:

  Weighting code (see
  [`weighting_schemes()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/weighting_schemes.md)).

- exclude:

  Standard points excluded by the user: a data.frame with columns `key`
  (see
  [`well_keys()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/well_keys.md))
  and `reason`.

- level:

  Confidence level of the concentration intervals.

- criteria:

  Acceptance criteria (see
  [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md)).

- extrapolate:

  Samples outside the quantification range that still get an exploratory
  value in `conc.est`: any of `"below"` (under the LLOQ) and `"above"`
  (over the ULOQ). Their flags are kept and they do not enter the sample
  result. With a limit of detection the extrapolation below stops at it.

- interval:

  For the quadratic models: the monotonic interval of concentrations
  (lower and upper bound) set by the user, or `NULL` for the range of
  the standards. The curve is inverted on the branch of the parabola
  that holds the interval, and the quantification range is limited to
  it. If the vertex of the parabola lies inside the interval, the
  concentrations are ambiguous and are not calculated (see
  [`quad_vertex()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/quad_vertex.md)).
  Ignored for the other models.

- background:

  Roles of the wells subtracted as background (see
  [`background_roles()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_roles.md));
  `NULL` for the default role of the plate (see
  [`default_background()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/default_background.md));
  `character(0)` subtracts nothing.

- exclude_background:

  Background wells excluded by the user: a data.frame with columns `key`
  and `reason`.

- subtract_background:

  Whether background subtraction was chosen; `NULL` for `TRUE` when
  `background` has roles. `FALSE` (or no roles) is the explicit choice
  of no subtraction. When subtraction was chosen but no well of the
  roles is usable (all excluded or without OD, or no role ticked), the
  background is unavailable: the run is not accepted, samples and
  quality controls get no concentration (flag
  `"Background unavailable"`), while the curve is fitted on the OD as
  measured for inspection.

- at_blank:

  Rule for a signal at or below the background on the original OD scale,
  applied alike to the calibrators, quality controls and samples (see
  [`blank_rules()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/blank_rules.md)):
  `"range"` (the default) inverts it like any other OD, `"exclude"`
  makes it not reportable. Ignored on log10 scales, where such a signal
  has no inverse.

- explore:

  Whether the exploratory values are calculated. Without it the result
  has no `conc.est`, the intervals belong only to the values in `conc`,
  and `extrapolate`, `lod` and `substitution` are ignored.

- lod:

  Limit of detection of the samples (see
  [`detection_limit()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/detection_limit.md)),
  used only by the substitutions from it (`"lod_sqrt2"`, `"lod_half"`):
  a positive concentration in the well (a LOD known for the method),
  `"blank"` for the experimental LOD of the run (3 SD of at least three
  background wells), or `NULL` for none. When it cannot be used the
  result has a note and no LOD.

- substitution:

  Values of the non-detects (see
  [`substitution_methods()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/substitution_methods.md)):
  `"none"`; `"fixed"` (`fixed_value`), given to the wells with OD at or
  below the blank; `"lod_sqrt2"` or `"lod_half"`, given to the wells
  whose signal lies below that of the LOD (their concentration would be
  below the LOD), the extrapolation below then stopping at the LOD. The
  value, a concentration in the well, is multiplied by the dilution
  factor and marked `"Substituted"`; the flag is kept and the value does
  not enter the sample result. Only for a curve that increases with the
  concentration: on a decreasing curve a weak signal means a high
  concentration, the option is then ignored with a note. A value that is
  not below the lowest calibrator of the range, or not below every
  extrapolated value (in the well), gets a note.

- fixed_value:

  The concentration in the well of the substitution `"fixed"`: a number
  of 0 or more.

## Value

A list with components:

- `model_direct`, `fit`: the fitted calibration (`lin_fit`, see
  [`fit_curve()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/fit_curve.md));

- `model`, `linear_scale`, `weights`, `interval`: settings;

- `monotonic`: `FALSE` if a quadratic curve turns inside its working
  interval (the concentrations are then not calculated);

- `nc_value`: background value subtracted from all ODs;

- `background`: the background correction (see
  [`background_summary()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_summary.md));

- `standard_data`: standards used in the fit (with `.key`; `OD`
  corrected, `OD.raw` as measured);

- `calibration_pool`: common set of calibration wells (with `.key`):
  background-subtracted standards with an OD, without those excluded by
  the user, before the restrictions of the model (see
  [`compare_models()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/compare_models.md));

- `excluded_standards`: standards not used in the fit with a `reason`;

- `exclusions`: standards excluded by the user (`standard`: level name,
  see
  [`standard_names()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/standard_names.md);
  `key`: position; `conc`, `OD`, `reason`);

- `original_fit`: with exclusions, the calibration fitted on all
  standards (`NULL` without exclusions or if it cannot be fitted);

- `exclusion_effect`: comparison of the original and the refitted
  calibration (see
  [`exclusion_effect()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/exclusion_effect.md);
  `NULL` without `original_fit`);

- `calibration_range`: quantification range (LLOQ, ULOQ) used for the
  flags;

- `standard_range`: range of all standard concentrations used in the
  fit;

- `quality`: quality assessment of the run (see
  [`assess_run()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_run.md));

- `back_calc`: back-calculated standards (see
  [`back_calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/back_calculate.md));

- `lack_of_fit`: lack-of-fit test (see
  [`lack_of_fit()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/lack_of_fit.md));

- `notes`: warnings as a list of messages (see
  [`message_text()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/message_text.md));

- `result`: sample results with `OD` as measured (before the blank is
  subtracted), `OD.corrected` (after it), `conc` (dilution-corrected,
  within the accepted range), `conc.est` (every value of the well, for
  exploration, see
  [`well_values()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/well_values.md);
  only with `explore`), its confidence interval `conc.lower`,
  `conc.upper` (`NA` when too wide to inform, see
  [`wide_interval()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/wide_interval.md)),
  `flag` (the Range status, see
  [FLAGS](https://ilya-v-smirnov.github.io/Linearity-App/reference/FLAGS.md)),
  `value.source` (see
  [`value_sources()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/value_sources.md)),
  `included` (used in the sample result under the default replicate
  groups, see
  [`included_wells()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/included_wells.md))
  and, when some wells have a signal at or below the background,
  `OD.le.blank` (logical; see
  [`classify_wells()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/classify_wells.md));

- `qc`: quality controls with the nominal concentration, OD as measured,
  the measured concentration, recovery (%), flag and `OD.le.blank` as
  for the samples (`NULL` if there are no QC wells);

- `explore`: whether the exploratory values are calculated;
  `extrapolate`: the extrapolations applied; `lod`: the limit of
  detection asked for (see
  [`detection_limit()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/detection_limit.md);
  `NULL` without one or without `explore`), used only when its `status`
  is `"ok"`; `substitution`: the substitution applied (`method`, see
  [`substitution_methods()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/substitution_methods.md),
  and `value`, the concentration in the well; `NA` for `"none"`);

- `at_blank`: the rule for a signal at or below the background (see
  [`blank_rules()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/blank_rules.md));
  `increasing`: whether the curve increases with the concentration (see
  [`curve_increasing()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/curve_increasing.md));

- `standard_keys`: the keys of all standard wells in the order of the
  plate;

- `standard_levels`: the IDs of the standard levels of the plan (see
  [`standard_level_map()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/standard_level_map.md)),
  used by every table, plot and message.

The background is the arithmetic mean of the wells of the chosen roles
(argument `background`): the blanks, the zero calibrator and the
negative control are kept apart. Columns `well` and `id` are kept in the
results when they contain values.

Optical densities, concentrations and recoveries are kept at full
precision, so that the rounding chosen for display cannot change the
assessment of the quality controls and the samples; the tables only show
them rounded (see
[`value_formats()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/value_formats.md)),
and the text of the report rounds them (see
[`round_result()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/round_result.md)).

## Examples

``` r
path <- system.file('extdata', 'bca_plate.xlsx', package = 'LinearityApp')
data <- check_assay(read_assay(path))
res <- calculate(data, '4PL', weights = '1/y2')
head(res$result)
#>   well id sample.name dilution     conc     OD sample.date conc.est conc.lower
#> 1   A3 X1          T1        5 2.062508 0.2230          NA 2.062508   1.719125
#> 2   A4 X1          T1        5 2.212338 0.2322          NA 2.212338   1.843579
#> 3   A5 X1          T1        5 2.263199 0.2353          NA 2.263199   1.885806
#> 4   B3 X2          T2        5 1.356377 0.1780          NA 1.356377   1.131753
#> 5   B4 X2          T2        5 1.469145 0.1854          NA 1.469145   1.225600
#> 6   B5 X2          T2        5 1.463013 0.1850          NA 1.463013   1.220497
#>   conc.upper value.source OD.corrected flag included
#> 1   2.474481 Interpolated      0.14615   OK     TRUE
#> 2   2.654857 Interpolated      0.15535   OK     TRUE
#> 3   2.716117 Interpolated      0.15845   OK     TRUE
#> 4   1.625583 Interpolated      0.10115   OK     TRUE
#> 5   1.761086 Interpolated      0.10855   OK     TRUE
#> 6   1.753718 Interpolated      0.10815   OK     TRUE
message_text(res$notes, 'en')
#> [1] "Some parameters of the 4PL model are not determined by the standards (e.g. the upper asymptote is not reached): the curve and the concentrations are valid, but the confidence intervals of the parameters are not reliable."
```

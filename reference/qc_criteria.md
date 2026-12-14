# Acceptance Criteria

Default values follow ICH M10 (2022) for ligand binding assays:
standards and QC within +-20 % of the nominal concentration (+-25 % at
the lowest and highest level), precision (CV) \<= 20 % (25 % at the ends
of the range), at least 75 % and at least 6 standard levels accepted, at
least 2/3 of all QC and 50 % of each QC level within limits, dilution
linearity within +-20 % with CV \<= 20 %.

## Usage

``` r
qc_criteria(
  std_bias = 20,
  std_bias_edge = 25,
  cv = 20,
  cv_edge = 25,
  min_fraction = 0.75,
  min_levels = 6,
  sample_cv = cv,
  sample_cv_edge = cv_edge,
  qc_bias = 20,
  qc_bias_edge = 25,
  qc_fraction = 2/3,
  qc_level_fraction = 0.5,
  dilution_bias = 20,
  dilution_cv = 20,
  range = "accepted",
  edge = 1.25,
  singlets = TRUE,
  replicate_loss = "documented",
  edge_levels = "plan",
  single_replicate = "report"
)
```

## Arguments

- std_bias, std_bias_edge:

  Allowed bias of back-calculated standards (%), inside the range and at
  the boundary calibrators (lowest and highest level).

- cv, cv_edge:

  Allowed CV of the back-calculated concentrations of a standard level
  (%), inside the range and at the boundary calibrators.

- min_fraction, min_levels:

  Minimum fraction and number of accepted standard levels.

- sample_cv, sample_cv_edge:

  Allowed CV of the concentrations of sample replicates (%), inside the
  range and near its ends; by default the same as `cv` and `cv_edge`.

- qc_bias, qc_bias_edge:

  Allowed bias of QC (%), inside the range and near its ends.

- qc_fraction, qc_level_fraction:

  Minimum fraction of all QC wells and of the wells of each QC level
  within limits.

- dilution_bias, dilution_cv:

  Allowed deviation (%) of a dilution from the mean of all dilutions of
  a sample, and CV (%) across dilutions.

- range:

  Quantification range: `"accepted"` (from the lowest to the highest
  accepted standard level) or `"all"` (all standards used in the fit).

- edge:

  Concentrations within this factor of the boundary calibrators (the
  lowest and highest accepted calibrator of the plate) use the `_edge`
  limits.

- singlets:

  Are standard levels planned as single wells accepted (by their bias,
  the CV cannot be assessed)? Only the plan counts: a level planned in
  replicate that keeps one result follows `replicate_loss`.

- replicate_loss:

  A standard level planned in replicate with a single back-calculated
  result: `"documented"` accepts it (by its bias, the CV cannot be
  assessed) only if every well lost before the fit was excluded by the
  user, who gives a reason; `"reject"` requires at least two
  back-calculated results whatever the reason of the loss. A well
  without an OD or left out automatically (OD \<= blank) is not a
  documented loss (see
  [`assess_standards()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_standards.md)).

- edge_levels:

  Which standard levels are the boundary calibrators that use the
  `_edge` limits of the standards: `"plan"` (the lowest and highest
  level of the plate plan, whatever wells are lost or excluded: a level
  keeps its limits when the fit gets narrower) or `"fit"` (the lowest
  and highest level with wells in the fit, after the exclusions: a rule
  the method has to state). The presets use `"plan"`.

- single_replicate:

  A sample replicate set planned in two or more wells with a single well
  within the accepted range: `"report"` gives its value as the result
  (the precision is not assessable), `"withhold"` gives no result. A
  well planned as single is not affected (see
  [`included_wells()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/included_wells.md)).

## Value

A list of class `lin_criteria`.

## Examples

``` r
qc_criteria()
#> $std_bias
#> [1] 20
#> 
#> $std_bias_edge
#> [1] 25
#> 
#> $cv
#> [1] 20
#> 
#> $cv_edge
#> [1] 25
#> 
#> $min_fraction
#> [1] 0.75
#> 
#> $min_levels
#> [1] 6
#> 
#> $sample_cv
#> [1] 20
#> 
#> $sample_cv_edge
#> [1] 25
#> 
#> $qc_bias
#> [1] 20
#> 
#> $qc_bias_edge
#> [1] 25
#> 
#> $qc_fraction
#> [1] 0.6666667
#> 
#> $qc_level_fraction
#> [1] 0.5
#> 
#> $dilution_bias
#> [1] 20
#> 
#> $dilution_cv
#> [1] 20
#> 
#> $range
#> [1] "accepted"
#> 
#> $edge
#> [1] 1.25
#> 
#> $singlets
#> [1] TRUE
#> 
#> $replicate_loss
#> [1] "documented"
#> 
#> $edge_levels
#> [1] "plan"
#> 
#> $single_replicate
#> [1] "report"
#> 
#> attr(,"class")
#> [1] "lin_criteria"
qc_criteria(std_bias = 15, std_bias_edge = 20, cv = 15, cv_edge = 20)  # chromatography
#> $std_bias
#> [1] 15
#> 
#> $std_bias_edge
#> [1] 20
#> 
#> $cv
#> [1] 15
#> 
#> $cv_edge
#> [1] 20
#> 
#> $min_fraction
#> [1] 0.75
#> 
#> $min_levels
#> [1] 6
#> 
#> $sample_cv
#> [1] 15
#> 
#> $sample_cv_edge
#> [1] 20
#> 
#> $qc_bias
#> [1] 20
#> 
#> $qc_bias_edge
#> [1] 25
#> 
#> $qc_fraction
#> [1] 0.6666667
#> 
#> $qc_level_fraction
#> [1] 0.5
#> 
#> $dilution_bias
#> [1] 20
#> 
#> $dilution_cv
#> [1] 20
#> 
#> $range
#> [1] "accepted"
#> 
#> $edge
#> [1] 1.25
#> 
#> $singlets
#> [1] TRUE
#> 
#> $replicate_loss
#> [1] "documented"
#> 
#> $edge_levels
#> [1] "plan"
#> 
#> $single_replicate
#> [1] "report"
#> 
#> attr(,"class")
#> [1] "lin_criteria"
```

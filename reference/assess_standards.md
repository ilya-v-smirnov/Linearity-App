# Assess Standard Levels

Back-calculates the standards used in the fit and checks, for each
level, the bias of the mean back-calculated concentration and the CV of
the back-calculated concentrations of the replicates. The boundary
calibrators use the `_edge` limits: by default the lowest and highest
level of the plate plan, which keep their limits, as the inner levels
keep theirs, when wells are excluded or lost; with `edge_levels = "fit"`
(see
[`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md))
the lowest and highest level with wells in the fit.

## Usage

``` r
assess_standards(fit, criteria = qc_criteria(), levels = NULL, wells = NULL)
```

## Arguments

- fit:

  A `lin_fit` object.

- criteria:

  See
  [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md).

- levels:

  Concentrations of all standard wells of the run (one value per well,
  so that the planned replicates are counted); by default the wells of
  the fit. Not used with `wells`.

- wells:

  All standard wells of the run with `conc` and `OD` (`NA` where the OD
  is missing); optionally `key` (well ID), `lost` (why a well is not in
  the fit: `"excluded"` by the user, `"missing"` OD or `"od_le_blank"`;
  `NA` for the wells of the fit) and `comment` (the reason given by the
  user). Without `lost`, a well without an OD is `"missing"` and the
  other wells left out of the fit have no known reason.

## Value

A data.frame with one row per level: `conc`, `role` (in the plate plan:
`"lowest"`, `"highest"` or `"inner"` level), `position` (in the range of
the fit: the same codes, `"none"` without wells in the fit), `n` (wells
in the fit), `n.planned`, `n.measured`, `n.calc` (back-calculated),
`od.mean`, `od.cv`, `calc.mean`, `calc.cv` (%), `bias` (%),
`bias.limit`, `cv.limit`, `status`, `pass`, `failed` (wells of the fit
without a back-calculated concentration: a data.frame with `key` and
`reason` for each level, see
[`inverse_reason()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/inverse_reason.md))
and `lost` (all wells of the level without a back-calculated
concentration, lost before the fit or by the inverse: a data.frame with
`key`, `reason` and `comment` for each level).

## Details

Each level counts its wells: planned (in the layout), measured (with an
OD), fitted (used in the fit) and back-calculated (with a concentration
from the inverse of the curve). The bias and the CV use the
back-calculated concentrations only; the CV of the OD is kept apart
(`od.cv`). The status of a level (`status`):

- `pass`, `fail`: the bias and the CV against their limits;

- `incomplete`: some fitted wells have no back-calculated concentration
  (e.g. the OD lies outside the asymptotes); not accepted;

- `pass_no_cv`: planned in replicate, one result is left and every well
  lost before the fit was excluded by the user (with a reason), as the
  rule `replicate_loss = "documented"` allows; accepted by its bias, the
  CV is unavailable;

- `replicate_lost`: planned in replicate, one result is left, and the
  rule requires two results (`replicate_loss = "reject"`) or a well was
  lost without a documented reason (no OD, OD \<= blank, ...); not
  accepted;

- `pass_singlet`, `singlet`: planned as a single well; accepted by its
  bias if the criteria allow singlets (`singlets`), otherwise not
  accepted;

- `no_points`: no well of the level in the fit; not accepted;

- `outside_interval`: the level lies outside the monotonic interval set
  for a quadratic curve (`fit$interval`); not accepted.

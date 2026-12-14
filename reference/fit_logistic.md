# Fit a Logistic Model with Several Starting Points

Minimises the weighted residual sum of squares with the
Levenberg-Marquardt algorithm
([`minpack.lm::nls.lm`](https://rdrr.io/pkg/minpack.lm/man/nls.lm.html))
from several starting points and returns the best converged solution
(see
[`lm_converged()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/lm_converged.md)):
a start stopped by a limit is not compared, even when its estimates are
finite. `nls.lm` is used directly (not `nlsLM`), because building an
`nls` object fails when the parameters are not identifiable (e.g. the
upper asymptote is not reached), although the curve itself is well
determined.

## Usage

``` r
fit_logistic(model, x, y, w)
```

## Arguments

- model:

  `"4PL"` or `"5PL"`.

- x, y, w:

  Concentrations, ODs and weights.

## Value

A list with `status` `"ok"`, `par` (named internal parameters) and `rss`
(weighted residual sum of squares); `list(status = "not_converged")` if
some start gave finite estimates but none converged; `NULL` if no start
gave finite estimates.

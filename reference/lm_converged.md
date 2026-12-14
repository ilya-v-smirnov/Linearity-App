# Has a Levenberg-Marquardt Fit Converged?

Has a Levenberg-Marquardt Fit Converged?

## Usage

``` r
lm_converged(info)
```

## Arguments

- info:

  The stop code of
  [`minpack.lm::nls.lm`](https://rdrr.io/pkg/minpack.lm/man/nls.lm.html).

## Value

`TRUE` for the convergence tests (1-4: relative reduction of the sum of
squares, relative change of the parameters, orthogonality of the
residuals to the Jacobian) and for a solution that cannot be improved at
machine precision (6-8); `FALSE` for improper input (0) and for the
limits on the calls (5) and on the iterations (-1 and 9).

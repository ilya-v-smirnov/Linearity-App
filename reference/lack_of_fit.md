# Lack-of-Fit F Test

Compares the residual variance with the variance of replicates (pure
error). The test is unavailable without replicates, with no more levels
than parameters of the model, and when the replicates of every level
read the same OD (as after importing rounded OD): the pure error is then
zero, up to rounding errors relative to the total scatter of the OD.

## Usage

``` r
lack_of_fit(fit)
```

## Arguments

- fit:

  A `lin_fit` object.

## Value

A list with `F`, `df1`, `df2`, `p` and `reason`: `NA` when the test is
done, otherwise why `p` is `NA`: `"no_replicates"`, `"too_few_levels"`
or `"zero_pure_error"`.

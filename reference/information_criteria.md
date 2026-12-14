# Information Criteria on the OD Scale

For models fitted on log10(OD) the log-likelihood is converted to the OD
scale (Jacobian of the transformation), so that AIC and BIC are
comparable between log-log and logistic models.

## Usage

``` r
information_criteria(fit)
```

## Arguments

- fit:

  A `lin_fit` object.

## Value

Named vector `AIC`, `BIC`.

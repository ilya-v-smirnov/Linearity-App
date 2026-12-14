# Back-Calculated Concentrations of the Standards

Back-Calculated Concentrations of the Standards

## Usage

``` r
back_calculate(fit)
```

## Arguments

- fit:

  A `lin_fit` object.

## Value

A data.frame with `conc` (nominal), `OD`, `calc`, `recovery` (%), `key`
(well ID, `NA` if the fit has none) and `reason` (why `calc` is missing,
see
[`inverse_reason()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/inverse_reason.md);
`NA` when it is not).

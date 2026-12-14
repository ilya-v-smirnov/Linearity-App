# Inverse Prediction with Confidence Intervals

The standard error of log(concentration) is obtained with the delta
method from the uncertainty of the curve parameters and of a single OD
measurement (residual variance divided by the weight of that OD). The
gradient is analytic for the polynomial models (see
[`poly_inverse_grad()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/poly_inverse_grad.md)),
numerical for the logistic ones.

## Usage

``` r
inverse_predict_ci(fit, od, level = 0.95)
```

## Arguments

- fit:

  A `lin_fit` object.

- od:

  Background-subtracted ODs.

- level:

  Confidence level.

## Value

A data.frame with `conc`, `lower`, `upper` and `cv` (%, from the
standard error of log concentration).

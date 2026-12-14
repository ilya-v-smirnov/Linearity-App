# Calibration Models

Polynomial models (`C` is the concentration, `OD` the
background-subtracted optical density):

## Usage

``` r
calibration_models()
```

## Value

Character vector of model codes.

## Details

- `LIN`: linear OD = a + b\*C;

- `QUAD`: quadratic OD = a + b*C + c*C^2;

- `LRM`: log-log linear log10(OD) = a + b\*log10(C);

- `QRM`: log-log quadratic log10(OD) = a + b*log10(C) + c*log10(C)^2.

`LRM` and `QRM` are fitted on the original scale (as `LIN` and `QUAD`)
when called with `linear = TRUE`.

Logistic models on the original OD scale:

- `4PL`: four-parameter logistic OD = d + (a - d) / (1 + (C/c)^b);

- `5PL`: five-parameter logistic OD = d + (a - d) / (1 + (C/c)^b)^g.

In the logistic models `a` is the response at zero concentration, `d` at
infinite concentration, `b` the slope factor and `g` the asymmetry. In
the 4PL `c` is the concentration at the midpoint of the response, (a +
d) / 2 (the EC50, and the inflection point on the log scale of the
concentration). In the 5PL `c` is a scale parameter: the response at C =
c is d + (a - d) / 2^g, the midpoint only when g = 1; the concentration
at the midpoint of the response is C50 = c (2^(1/g) - 1)^(1/b), given as
a row of its own in the coefficients (see
[`get_coef_ci()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/get_coef_ci.md)).

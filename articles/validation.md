# Validation of the calculations

The curve fits and the back-calculated concentrations of Linearity App
are compared with two independent programs:

- [`drc`](https://cran.r-project.org/package=drc), the R package for
  dose–response curves;
- [`nls()`](https://rdrr.io/r/stats/nls.html), the nonlinear least
  squares of R itself (algorithm `port`).

The app fits its logistic curves with a third algorithm
(Levenberg–Marquardt, package `minpack.lm`). The references start from
the data, not from the solution of the app, so an agreement means that
different algorithms found the same curve.

The tables of the comparison are calculated when this page is built,
with LinearityApp 0.5.0, R version 4.6.2 (2026-10-29) and drc 4.0.0.

## What this page is, and what it is not

It verifies the **calculations**: the same data and the same model give
the same numbers as other software. It is not a validation of an assay,
and not a validation of a computerised system for regulated (GxP) use.
Both are done by the laboratory for its own method and installation.

## One ELISA in three programs

Run 1 of the data set `DNase`, an ELISA of recombinant DNase in rat
serum (Davidian and Giltinan, 1995). It is a part of R, so anyone can
repeat the comparison.

| Fit             | Parameter | Linearity App |     drc |     nls |
|:----------------|:----------|--------------:|--------:|--------:|
| 4PL, no weights | a         |       -0.0079 | -0.0079 | -0.0079 |
|                 | b         |        0.9411 |  0.9411 |  0.9411 |
|                 | c         |        4.5150 |  4.5150 |  4.5150 |
|                 | d         |        2.3772 |  2.3772 |  2.3772 |
| 4PL, 1/y²       | a         |       -0.0329 | -0.0328 | -0.0329 |
|                 | b         |        0.8087 |  0.8092 |  0.8087 |
|                 | c         |        7.2618 |  7.2421 |  7.2618 |
|                 | d         |        2.9000 |  2.8968 |  2.9000 |
| 5PL, no weights | a         |       -0.0062 | -0.0062 | -0.0062 |
|                 | b         |        0.9545 |  0.9545 |  0.9545 |
|                 | c         |        3.9100 |  3.9100 |  3.9095 |
|                 | d         |        2.4445 |  2.4445 |  2.4446 |
|                 | g         |        0.8704 |  0.8704 |  0.8703 |

The parameters are those of
[Methods](https://ilya-v-smirnov.github.io/Linearity-App/articles/methods.html#calibration-models).
The concentrations back-calculated from the 4PL curve with 1/y² weights:

|   OD | Linearity App |    drc |    nls | 95 % interval (app) |
|-----:|--------------:|-------:|-------:|--------------------:|
| 0.05 |        0.0915 | 0.0915 | 0.0915 |     0.0842 – 0.0994 |
| 0.10 |        0.1676 | 0.1677 | 0.1676 |       0.151 – 0.186 |
| 0.25 |        0.4567 | 0.4567 | 0.4567 |       0.407 – 0.513 |
| 0.50 |        1.1296 | 1.1294 | 1.1296 |        0.986 – 1.29 |
| 1.00 |        3.4178 | 3.4168 | 3.4178 |         2.86 – 4.09 |
| 1.50 |        8.1233 | 8.1234 | 8.1233 |         6.34 – 10.4 |

### Repeat it

``` r

run1 <- with(DNase[DNase$Run == 1, ], data.frame(conc, OD = density))

app <- fit_curve(run1, "4PL", weights = "none")
get_coef_ci(app)[, c("coef", "est")]
#>   coef          est
#> 1    a -0.007897237
#> 2    b  0.941106447
#> 3    c  4.514993431
#> 4    d  2.377239710

# drc: c is the response at zero concentration, d the upper plateau,
# e the EC50, and b has the opposite sign
coef(drc::drm(OD ~ conc, data = run1, fct = drc::LL.4()))
#> b:(Intercept) c:(Intercept) d:(Intercept) e:(Intercept) 
#>  -0.940834721  -0.007941158   2.377936603   4.518090554
```

Two differences of convention matter in a comparison with `drc`:

- **Weights.** `drc` 4.0 divides the residuals by `weights`, so it
  expects standard deviations. The scheme 1/y² is `weights = y` there.
- **The 5PL.** `LL.5()` with a negative `b`, its default for an
  increasing curve, is asymmetric on the other side than the 5PL of the
  app. It is the same curve family only with a positive `b`.

## Fourteen calibrations

The 11 runs of `DNase` and the three real data sets installed with the
package (ELISA of sMICB, BCA, Griess), each without weights, with 1/y
and with 1/y²: 84 fits. Each fit is compared at 20 concentrations over
the range of the standards.

### The standards determine the parameters

The largest difference of a back-calculated concentration from that of
the app:

| Model | Fits |       nls |     drc |
|:------|-----:|----------:|--------:|
| 4PL   |   37 | 0.00018 % | 0.099 % |
| 5PL   |   14 |  0.0013 % |  0.32 % |

The largest difference of a parameter:

| Model | Fits |      nls |    drc |
|:------|-----:|---------:|-------:|
| 4PL   |   37 | 0.0033 % | 0.51 % |
| 5PL   |   14 |   0.29 % |  160 % |

The larger differences from `drc` come from its 5PL fits that stopped
before the minimum: the weighted residual sum of squares of `drc` was up
to 0.33 % higher than that of the app.
[`nls()`](https://rdrr.io/r/stats/nls.html) confirms the solution of the
app.

### The standards do not determine the parameters

When the standards do not reach the upper plateau, as in the BCA
example, or do not determine the asymmetry of a 5PL, many sets of
parameters describe the same curve. The app warns about such a fit. The
parameters then differ between programs without any meaning, but the
concentrations within the range of the standards still agree:

| Model | Fits |      nls |   drc |
|:------|-----:|---------:|------:|
| 4PL   |    5 | 0.0052 % |   2 % |
| 5PL   |   28 |   0.19 % | 1.5 % |

Here too the fits of `drc` had a higher residual sum of squares than
those of the app.

Do not report or compare the parameters of these fits. With a 5PL they
are 28 of 42: a 5PL needs more standard levels near both plateaus than a
usual plate has.

## Confidence intervals

The interval of the app covers the uncertainty of the curve and of the
new well. `drc` and [`nls()`](https://rdrr.io/r/stats/nls.html) offer no
such interval, so it is checked by simulation. The true curve is known,
8 standard levels in duplicate and one well of each sample are measured
with a random error, and the 95 % interval should hold the true
concentration in 95 % of the runs.

| Model | Measurement error     | 15 pg/ml | 60 pg/ml | 250 pg/ml | 700 pg/ml |
|:------|:----------------------|---------:|---------:|----------:|----------:|
| 4PL   | Constant CV (4 %)     |     95.1 |     94.3 |      94.8 |      94.2 |
| 4PL   | Constant SD (0.02 OD) |     95.4 |     95.3 |      94.8 |      96.1 |
| 5PL   | Constant CV (4 %)     |     94.4 |     95.0 |      94.3 |      95.2 |
| 5PL   | Constant SD (0.02 OD) |     95.6 |     95.9 |      94.6 |      94.6 |

Intervals that hold the true concentration, % {.table
style="width:100%;"}

The coverage is between 94.2 % and 96.1 %, over 2 000 runs for each row
(the random error of a value is about ±1 %). The weighting was the one
that matches the error; the standards ran from 7.8 to 1000 pg/ml. The
table is made by
[`data-raw/make_validation.R`](https://github.com/ilya-v-smirnov/Linearity-App/blob/main/data-raw/make_validation.R).

## Limits

- **The 5PL is asymmetric on one side only.** For some data the mirrored
  curve, which `drc` fits by default, has a lower residual sum of
  squares. Compare the 5PL with the 4PL and look at the residuals before
  choosing it.
- **The asymmetry `g` is not fitted below 0.05.**
- No software of a plate reader has been compared yet.

The automated tests of the package repeat the comparison with `drc` and
[`nls()`](https://rdrr.io/r/stats/nls.html) on a part of these data at
every change of the code.

## Reference

Davidian M, Giltinan DM. *Nonlinear Models for Repeated Measurement
Data*. Chapman and Hall; 1995. Data:
[`?DNase`](https://rdrr.io/r/datasets/DNase.html) in R.

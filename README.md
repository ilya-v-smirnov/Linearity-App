# Linearity App

<!-- badges: start -->
[![R-CMD-check](https://github.com/ilya-v-smirnov/Linearity-App/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ilya-v-smirnov/Linearity-App/actions/workflows/R-CMD-check.yaml)
[![test-coverage](https://github.com/ilya-v-smirnov/Linearity-App/actions/workflows/test-coverage.yaml/badge.svg)](https://github.com/ilya-v-smirnov/Linearity-App/actions/workflows/test-coverage.yaml)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE.md)
<!-- badges: end -->

An open-source R package and Shiny app for standard curve analysis of plate assays (ELISA, BCA, Griess). It goes from
the plate layout to a fitted curve, sample concentrations with 95 % confidence intervals, a quality assessment based on
ICH M10 and a Word or PDF report.

**[Try it online](https://isapps.shinyapps.io/Linearity-App/)** ·
**[Example report (PDF)](https://github.com/ilya-v-smirnov/Linearity-App/blob/main/docs/example-report.pdf)** ·
[User guide](https://ilya-v-smirnov.github.io/Linearity-App/articles/user-guide.html) ·
[Methods](https://ilya-v-smirnov.github.io/Linearity-App/articles/methods.html) ·
[Validation](https://ilya-v-smirnov.github.io/Linearity-App/articles/validation.html)

![A synthetic IL-6 ELISA in the app: import of the plate, weighted 4PL curve, check of the samples and QC, report](man/figures/demo.gif)

- Six calibration models, including 4PL and 5PL, with weighting and a comparison of models
- Samples outside the quantification range are flagged, not extrapolated, by default
- Checks of calibrators, quality controls, replicate precision and dilution linearity
- Standards are excluded only with a reason, and the report lists them
- A run is saved to a file and reopened with its data, settings and exclusions
- Interface and reports in English and Russian

## Installation

```r
# install.packages("remotes")
remotes::install_github("ilya-v-smirnov/Linearity-App")
LinearityApp::run_app()
```

## Use from R

```r
library(LinearityApp)
path <- system.file("extdata", "bca_plate.xlsx", package = "LinearityApp")
res <- calculate(check_assay(read_assay(path)), model = "4PL", weights = "1/y2")
res$result            # concentrations, confidence intervals and flags
res$quality$accepted  # verdict of the run
```

## Validation

The fits and the back-calculated concentrations were compared with two independent programs, `nls()` of R and the package
[`drc`](https://cran.r-project.org/package=drc), on 14 real calibrations with three weightings. The largest difference of a
concentration, for the fits whose parameters the standards determine:

| Model | Fits | `nls` | `drc` |
|-------|-----:|------:|------:|
| 4PL | 37 | 0.0002 % | 0.1 % |
| 5PL | 14 | 0.002 % | < 1 % |

In simulations the 95 % confidence intervals hold the true concentration in 94–96 % of the runs. The
[validation page](https://ilya-v-smirnov.github.io/Linearity-App/articles/validation.html) has the parameters, the other
fits, the limits and the code to repeat the comparison.

## License and contact

MIT License. Questions and problems: [GitHub issues](https://github.com/ilya-v-smirnov/Linearity-App/issues) or
**smirnov.iv.mail@gmail.com**. To work on the code, see [CONTRIBUTING.md](CONTRIBUTING.md).

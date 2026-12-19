# Linearity App

<!-- badges: start -->
[![R-CMD-check](https://github.com/ilya-v-smirnov/Linearity-App/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ilya-v-smirnov/Linearity-App/actions/workflows/R-CMD-check.yaml)
[![test-coverage](https://github.com/ilya-v-smirnov/Linearity-App/actions/workflows/test-coverage.yaml/badge.svg)](https://github.com/ilya-v-smirnov/Linearity-App/actions/workflows/test-coverage.yaml)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE.md)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25216559.svg)](https://doi.org/10.5281/zenodo.25216559)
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

## Origins

Linearity App grew out of my own ELISA development:

- **2016.** I wrote the first version as a PhD student in the Hybridoma Technology Laboratory of the Russian Research
  Centre for Radiology and Surgical Technologies, to measure soluble endoglin in plasma, urine and cerebrospinal fluid
  ([Smirnov et al., 2018](https://doi.org/10.1080/00365513.2018.1516892)). It fitted log–log linear and quadratic curves
  and documented each run in a Word file.
- **2023.** For ELISAs of soluble MICA and MICB I added residual plots, to choose the curve model on better grounds
  ([Stolbovaya et al., 2025](https://doi.org/10.1111/tan.70039)).
- **2025.** The app was generalised to colorimetric assays (BCA, Griess) and its code became public.
- **2026.** With the help of AI I rebuilt it as the present package: 4PL and 5PL models, detection of samples outside the
  curve, assessment of quality controls, an interactive plate layout and extended Word and PDF reports.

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

## AI assistance

The 2026 version was written with AI coding tools: Claude Code and, for a few changes, Codex. ChatGPT Astra 6.2 was used
to look for errors in the code and problems in the design of the app. The instructions for the tools are in
[CLAUDE.md](https://github.com/ilya-v-smirnov/Linearity-App/blob/main/CLAUDE.md) and
[AGENTS.md](https://github.com/ilya-v-smirnov/Linearity-App/blob/main/AGENTS.md), and the commits made with Claude
name it as co-author.

The design, the statistical methods and the acceptance criteria are my decisions. The calculations are checked by
automated tests and against independent software (see [Validation](#validation)).

## Citation

> Smirnov I. Linearity App: standard curve analysis for plate assays. Zenodo. https://doi.org/10.5281/zenodo.25216559

This DOI always leads to the latest version; each version has its own DOI on Zenodo (0.5.0:
[10.5281/zenodo.25216560](https://doi.org/10.5281/zenodo.25216560)). In R: `citation("LinearityApp")`.

## License and contact

MIT License. Questions and problems: [GitHub issues](https://github.com/ilya-v-smirnov/Linearity-App/issues) or
**smirnov.iv.mail@gmail.com**. To work on the code, see [CONTRIBUTING.md](CONTRIBUTING.md).

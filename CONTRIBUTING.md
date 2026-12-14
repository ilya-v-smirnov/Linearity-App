# Contributing to Linearity App

Please report problems and suggestions as
[issues](https://github.com/ilya-v-smirnov/Linearity-App/issues).

## Development

``` r

# install development tools
install.packages(c("roxygen2", "testthat", "covr", "lintr", "pkgdown"))

roxygen2::roxygenise()        # update NAMESPACE and documentation
testthat::test_local()        # run tests
covr::package_coverage()      # test coverage
lintr::lint_package()         # static code analysis
pkgdown::build_site()         # documentation site, written to _site/
```

Run the app from the source tree without installing it:
[`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html) (uses
`app.R`).

## Continuous integration

GitHub Actions run `R CMD check` on Windows, macOS and Linux, measure
the test coverage (minimum 80 %) and run `lintr` on every pull request,
with fixed versions of R and the packages. The current versions are
checked weekly (`latest-packages`).

## Documentation

The user guide, the methods and the validation are the vignettes
`vignettes/user-guide.Rmd`, `vignettes/methods.Rmd` and
`vignettes/validation.Rmd`. The comparison with other software is
calculated when the validation page is built; the simulated coverage of
the intervals is made by `data-raw/make_validation.R`. The README
repeats the main numbers: update them after a change of the fit.

The workflow `pkgdown` publishes the vignettes with the function
reference on the [documentation
site](https://ilya-v-smirnov.github.io/Linearity-App/) after each push
to `main`. Update them together with the behaviour they describe. The
menu Help of the app links to the user guide on the site.

## Release

1.  Set the version in `DESCRIPTION` and `CITATION.cff` (with the date
    of the release) and describe the changes in `NEWS.md`.
2.  When the checks on GitHub pass, tag the commit `v<version>` and
    publish a release from the tag. Zenodo archives it and gives it a
    DOI.

## Deployment to shinyapps.io

Run `rsconnect::deployApp()` from the project folder. The package
versions are taken from the local library, so update it and check the
app before publishing. `.rscignore` lists the files that are not
uploaded (tests, documentation, `data-raw/`): add new files that the app
does not need.

## Project structure

| Path | Content |
|----|----|
| `R/calibration.R` | [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md): the whole calculation of a run |
| `R/background.R`, `R/standards.R`, `R/well_flags.R` | background subtraction, standards used for fitting, flags and values of wells |
| `R/models.R` | calibration models, weighting, inverse prediction with confidence intervals, model comparison |
| `R/criteria.R` | acceptance criteria and their presets |
| `R/quality.R`, `R/quality_standards.R`, `R/quality_samples.R` | run verdict and QC, standards, samples |
| `R/replicates.R`, `R/dilution.R` | replicate sets, dilution linearity |
| `R/io.R`, `R/plate.R`, `R/plate_maps.R`, `R/validate.R`, `R/template.R` | reading (table and plate formats), validation, templates |
| `R/aggregate.R`, `R/plots.R` | summary tables, plots |
| `R/report.R`, `R/report_diagnostics.R`, `R/report_tables.R`, `R/report_word.R` | content of the report, Word report |
| `R/report_pdf.R`, `R/export_tables.R` | PDF report, workbook of all tables |
| `R/analysis_file.R` | analysis file: saving and restoring a run, examples of the menu |
| `R/i18n.R`, `inst/i18n/*.yml` | translations |
| `R/app_*.R`, `R/mod_*.R` | Shiny application and modules |
| `R/export_lock.R`, `R/curve_display.R` | export buttons shared by the steps, display helpers of the standard curve step |
| `inst/extdata`, `inst/examples`, `data-raw` | example data, demonstration analyses and the scripts that create them |
| `vignettes`, `_pkgdown.yml` | documentation site |
| `tests/testthat` | automated tests |

## Adding an example

The menu **Load an example** opens the analysis files of `inst/examples`
(made by `data-raw/make_demo.R` and `data-raw/make_demo_smicb.R`). To
add one, save it there with **Download analysis** and list it in
`inst/examples/demos.yml`.

The example report `docs/example-report.pdf` is made from the first
example by `data-raw/make_example_report.R`: run it after a change of
the report or of the example. The animation of the README,
`man/figures/demo.gif`, is recorded from the running app by
`data-raw/make_demo_gif.py` (Python with Edge or Chrome): run it after a
visible change of the interface.

## Adding a language

Copy `inst/i18n/en.yml` to `inst/i18n/<code>.yml`, translate the texts
(keep the keys and `{placeholders}`) and add the code to
[`supported_languages()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/supported_languages.md)
in `R/i18n.R`. The tests check that all dictionaries have the same keys
and placeholders.

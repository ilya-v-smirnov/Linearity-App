# Colours of the Sample Infographics

The quantification status uses the colours of the infographic of the
Results step (see
[`flags_ui()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/flags_ui.md)):
red at or below the blank, orange below the lowest calibrator, green
quantified, blue above the highest calibrator, grey other. The precision
of the replicates and the accuracy of the QC use a neutral blue-grey for
"within limits" and red for "outside". The same colours are set in
`inst/app/www/linapp.css`.

## Usage

``` r
sample_colours()
```

## Value

A named character vector.

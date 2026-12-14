# Count Original Samples with a Result for the Diagnostic Page

A sample (the identity of the agreement between dilutions) counts once
when one of its technical replicate sets has a mean within the range,
its replicate precision is not above the limit and its dilutions do not
disagree: the sets and the dilutions of the result summary (see
[`assess_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_samples.md)),
so that the count follows its rules (a single replicate counts unless it
is withheld). Exploratory values do not count. The other samples get one
reason each, as the warnings of the summary: the dilutions disagree, the
precision is above the limit, one replicate only was usable, or no value
lies within the range.

## Usage

``` r
report_sample_counts(wells, assessment, run)
```

## Arguments

- wells:

  Well-level sample results.

- assessment:

  Output of
  [`assess_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_samples.md).

- run:

  Status of the run (see
  [`report_run_diagnostics()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_run_diagnostics.md)):
  only an accepted run reports its samples.

## Value

A list with `total` (samples), `qualified` (`NULL` when the run is not
accepted) and `reasons` (a named count).

# Analyses Allowed by the Design of the Experiment

Read from the layout of the plate, not from the values obtained: a
design with replicates whose wells all fall outside the range still has
replicates, whose sets say why they have no value. The result summary
shows only the analyses the design allows.

## Usage

``` r
sample_design(result, qc = NULL)
```

## Arguments

- result:

  Well-level sample results.

- qc:

  Well-level QC results, or `NULL`.

## Value

A list of three logicals: `replicates` (a technical replicate set, see
[`technical_sets()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/replicate_keys.md),
planned in two or more wells), `dilutions` (a sample measured at two or
more dilutions) and `qc` (QC wells on the plate).

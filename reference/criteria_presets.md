# Presets of the Acceptance Criteria

- `ich_m10`: ICH M10 (2022) for ligand binding assays (LBA), the
  defaults of
  [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md);

- `colorimetric`: tighter limits for colorimetric assays (BCA, Griess).

## Usage

``` r
criteria_presets(part = c("standards", "samples"))
```

## Arguments

- part:

  `"standards"` (the criteria of the standard curve step) or `"samples"`
  (the replicates, quality controls and dilutions of the result summary
  step).

## Value

A named list (by preset code) of lists: `std_bias`, `std_bias_edge`,
`cv`, `cv_edge`, `min_fraction` and `min_levels` for the standards;
`sample_cv`, `sample_cv_edge`, `qc_bias`, `qc_bias_edge`, `qc_fraction`,
`qc_level_fraction`, `dilution_bias` and `dilution_cv` for the samples.

## Details

The custom criteria of a method start from those of `ich_m10`.

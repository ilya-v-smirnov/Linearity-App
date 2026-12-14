# Edit Wells of a Plate Layout

Selected wells become standards (one level `Sk`, or levels `S1...Sn`
assigned in the order of filling and repeated as needed), blanks of a
kind (`B`, `CB`, `BS`), zero calibrators (`Z`), no-capture controls
(`NCC-W`, `NCC-Xk` with sample `Xk`, `NCC-Sk` with calibrator level
`Sk`), quality controls of one level (`QC1`, `QC2`, ...), samples (each
selected well starts one, see
[`grow_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/grow_samples.md))
or empty wells. Samples are then renumbered `X1...XN` in the order of
filling, and the no-capture controls follow their sample.

## Usage

``` r
edit_layout(
  grid,
  wells,
  action = c("standard", "blank", "chromogen_blank", "blank_sample", "zero", "ncc_wash",
    "ncc_sample", "ncc_standard", "qc", "sample", "empty"),
  n.levels = 7,
  by = "column",
  qc_level = 1,
  std_level = 0,
  sample_reps = 1,
  sample_dir = "horizontal"
)
```

## Arguments

- grid:

  Character matrix of well codes (see
  [`plate_layout_codes()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_layout_codes.md)).

- wells:

  Well names, e.g. `c("A1", "B1")`.

- action:

  `"standard"`, `"blank"`, `"chromogen_blank"`, `"blank_sample"`,
  `"zero"`, `"ncc_wash"`, `"ncc_sample"`, `"ncc_standard"`, `"qc"`,
  `"sample"` or `"empty"`.

- n.levels:

  Number of standard levels.

- by:

  Filling direction: `"column"` or `"row"`.

- qc_level:

  Level of the quality control (for `action = "qc"`), the number of the
  sample (`"ncc_sample"`) or of the calibrator level (`"ncc_standard"`).

- std_level:

  Level of the standard (`action = "standard"`); `0` assigns the levels
  `S1...Sn` in the order of filling.

- sample_reps:

  Replicates of the sample started by each selected well
  (`action = "sample"`).

- sample_dir:

  Direction of the replicates: `"horizontal"` or `"vertical"`.

## Value

The edited matrix.

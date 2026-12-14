# Create a Plate Template Workbook

Standards (in `n.standard` series, each followed by a blank) and samples
are placed on the plate (see
[`plate_layout_codes()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_layout_codes.md)),
or a ready layout is used. The layout can be edited in the workbook
before the measurement.

## Usage

``` r
make_plate_template(
  file,
  size = 96,
  start = 100,
  step = 2,
  n.levels = 7,
  n.standard = 2,
  n.sample = 10,
  sample_reps = 1,
  by = "column",
  standards = "before",
  layout = NULL,
  lang = "en",
  sample_dir = "horizontal"
)
```

## Arguments

- file:

  Output `.xlsx` path.

- size:

  Plate size: 96 or 384.

- start:

  Highest standard concentration.

- step:

  Dilution step of the standard series.

- n.levels:

  Number of standard levels.

- n.standard:

  Number of standard series.

- n.sample:

  Number of samples.

- sample_reps:

  Replicates per sample.

- by:

  Filling direction: `"column"` or `"row"`.

- standards:

  Position of the standards: `"before"` or `"after"` the samples.

- layout:

  Optional character matrix of well codes of the plate size; when given,
  `n.standard`, `n.sample`, `sample_reps`, `sample_dir`, `by` and
  `standards` are ignored.

- lang:

  Language of sheet names and instructions.

- sample_dir:

  Direction of the replicates of a sample: `"horizontal"` (in one row)
  or `"vertical"` (in one column).

## Value

The path, invisibly.

## Examples

``` r
path <- tempfile(fileext = '.xlsx')
make_plate_template(path, n.sample = 20, lang = 'ru')
```

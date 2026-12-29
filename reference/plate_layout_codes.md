# Arrange Codes on a Plate

Each standard series (levels `S1...Sn` followed by a wash-buffer blank
`B` or a zero calibrator `Z`) starts in a new column (`by = "column"`)
or row (`by = "row"`), side by side. Series longer than a column (row)
go on together in the next ones: with two series of 9 levels, `S1...S8`
fill columns 1 and 2, `S9` and the blank go to columns 3 and 4. Samples
placed after the standards take the free wells from the one after the
first series on, also those left on the lines of the standards;
standards placed after the samples start on a new line. The replicates
of a sample stand side by side (see
[`place_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/place_samples.md));
samples are numbered `X1...XN` in the order of filling.

## Usage

``` r
plate_layout_codes(
  size,
  n.levels,
  n.standard,
  n.sample,
  sample_reps = 1,
  by = c("column", "row"),
  standards = c("before", "after"),
  series_blank = c("B", "Z"),
  sample_dir = c("horizontal", "vertical")
)
```

## Arguments

- size:

  Plate size: 96 or 384.

- n.levels:

  Number of standard levels.

- n.standard:

  Number of standard series.

- n.sample:

  Number of samples.

- sample_reps:

  Replicates per sample (wells with the same code).

- by:

  Filling direction: `"column"` or `"row"`.

- standards:

  Position of the standards: `"before"` or `"after"` the samples.

- series_blank:

  Code of the well after each standard series: `"B"` (wash-buffer blank)
  or `"Z"` (zero calibrator).

- sample_dir:

  Direction of the replicates of a sample: `"horizontal"` (in one row)
  or `"vertical"` (in one column).

## Value

A character matrix of well codes with row and column names.

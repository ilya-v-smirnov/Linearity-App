# Write a Long Table Template

Writes
[`make_long_table()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/make_long_table.md)
to an Excel workbook; the name, date and dilution of a no-capture
control with a sample are formulas repeating those of its sample, so
they are filled in once. A name or a date already given, or a dilution,
is written as a value in both.

## Usage

``` r
write_long_table(table, file)
```

## Arguments

- table:

  Output of
  [`make_long_table()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/make_long_table.md).

- file:

  Output `.xlsx` path.

## Value

The path, invisibly.

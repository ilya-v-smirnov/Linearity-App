# Round a Result Table for the Report

[`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md)
keeps the optical densities and the concentrations at full precision, on
which the quality controls and the samples are assessed. The report
shows its tables as text: they are rounded here, as the interactive
tables and the workbooks show them (see
[`value_formats()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/value_formats.md)),
so that the rounding cannot change a status.

## Usage

``` r
round_result(result, round_fun = signif, round_par = 3, bias_limit = NULL)
```

## Arguments

- result:

  Result or QC table from
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- round_fun, round_par:

  Rounding of the concentrations (`conc`, `conc.est`, `conc.lower`,
  `conc.upper`); the optical densities (`OD`, `OD.corrected`) keep
  [`od_digits()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/od_digits.md)
  significant digits and the recovery of the quality controls 0.1 %.

- bias_limit:

  Allowed bias (%) of each quality control, in the order of the rows
  (`bias.limit` of the wells of
  [`assess_qc()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_qc.md)):
  a recovery that would read as 100 % +- the limit while it is not gets
  more decimals (see
  [`limit_digits()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/limit_digits.md)).

## Value

The table with rounded values; `NULL` for `NULL`.

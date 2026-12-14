# Status of a Standard Level for Display

Status of a Standard Level for Display

## Usage

``` r
standard_status(status, lang = "en", bias_failed = NULL, cv_failed = NULL)
```

## Arguments

- status:

  Codes from
  [`assess_standards()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_standards.md).

- lang:

  Language code.

- bias_failed, cv_failed:

  Logical vectors along `status`: the mean bias or the CV of the level
  exceeds its limit. A failed level (`"fail"`) is marked with the
  criterion it fails; without them, with the mark alone.

## Value

Character vector: the mark of accepted levels, the mark and the failed
criterion of failed levels, a short text for the other statuses.

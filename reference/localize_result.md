# Translate the Status Columns of a Result Table

Translate the Status Columns of a Result Table

## Usage

``` r
localize_result(result, lang = "en")
```

## Arguments

- result:

  Result table from
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- lang:

  Language code.

## Value

The table with translated `flag` and `included`, the short labels of
`value.source` (see
[`value_source_labels()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/value_source_labels.md)),
and without `OD.le.blank`: a signal at or below the background reads
from `OD.corrected`.

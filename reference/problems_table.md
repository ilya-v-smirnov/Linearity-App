# Problems as a Table for Display

Problems as a Table for Display

## Usage

``` r
problems_table(problems, lang = "en")
```

## Arguments

- problems:

  A list of problems (attribute `problems` of the data, or the
  `problems` field of the error raised by
  [`check_assay()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/check_assay.md)).

- lang:

  Language code.

## Value

A data.frame with translated columns severity, location and message;
`NULL` if there are no problems.

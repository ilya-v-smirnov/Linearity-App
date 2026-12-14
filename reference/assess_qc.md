# Assess Quality Controls

Assess Quality Controls

## Usage

``` r
assess_qc(qc, range, criteria = qc_criteria())
```

## Arguments

- qc:

  Well-level QC results from
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- range:

  Quantification range.

- criteria:

  See
  [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md).

## Value

A list with `levels` (one row per QC: `id`, `nominal`, `n`, `n.pass`,
`mean`, `cv`, `bias`, `bias.limit`, `pass`), `wells` (the QC wells with
`bias` and `pass`) and `accepted` (the QC rule).

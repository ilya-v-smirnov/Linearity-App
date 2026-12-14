# Precision of a Row of the Summary

The CV is computed within each technical replicate set of the row. The
row shows its worst set: `"high_cv"` if a set exceeds its limit,
otherwise `"not_assessable"` if a set has fewer than two used wells,
otherwise `"ok"`. Sets without used wells do not contribute to the
result of the row and are not considered.

## Usage

``` r
group_precision(conc, dilution, set, range = NULL, criteria = qc_criteria())
```

## Arguments

- conc, dilution:

  Concentrations and dilutions of the wells used.

- set:

  Replicate sets of these wells (see
  [`technical_sets()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/replicate_keys.md)).

- range:

  Quantification range, or `NULL`.

- criteria:

  See
  [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md).

## Value

A list with `cv` (of the set farthest above or closest to its limit;
`NA` when none can be computed), `limit` and `status`.

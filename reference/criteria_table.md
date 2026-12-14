# Acceptance Criteria as a Table

For the report of a custom type of analysis: the limits and rules of the
editor of the criteria (see
[`mod_criteria_edit_ui()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/mod_criteria.md)),
one per row, under their group (standards, replicates, quality controls,
dilution linearity); the rule of a sample with one usable replicate goes
with the replicates.

## Usage

``` r
criteria_table(criteria, lang = "en")
```

## Arguments

- criteria:

  A `lin_criteria` object (see
  [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md)).

- lang:

  Language code.

## Value

A data.frame with the group, the criterion and its value (text), with
translated column names.

# Effect of Excluded Points in the App

Effect of Excluded Points in the App

## Usage

``` r
exclusion_effect_ui(tables, ns, criteria, lang)
```

## Arguments

- tables:

  Output of
  [`exclusion_effect_tables()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/exclusion_effect_tables.md).

- ns:

  Namespace function of the module.

- criteria:

  See
  [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md).

- lang:

  Language code.

## Value

A shiny tag, or `NULL` without exclusions.

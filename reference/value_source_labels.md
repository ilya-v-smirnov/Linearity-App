# Short Labels of the Value Sources

Shown in the tables and exports, the same in every language, so that a
filter on an imported table does not depend on the language of the app.
`"None"` rather than `"NA"`, which R would read as a missing value.

## Usage

``` r
value_source_labels()
```

## Value

A named character vector: the label of each code of
[`value_sources()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/value_sources.md).

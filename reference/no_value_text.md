# Reason Why a Replicate Set Has No Value

The range status of its wells (see
[FLAGS](https://ilya-v-smirnov.github.io/Linearity-App/reference/FLAGS.md))
without the statuses of the set and of the sample (`High CV`,
`Dilution non-linear`).

## Usage

``` r
no_value_text(flags, estimates = FALSE, lang = "en")
```

## Arguments

- flags:

  Flags of the sets (codes separated by `"; "`).

- estimates:

  `TRUE` for the exploratory values (see
  [`assess_estimates()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_estimates.md)):
  "no value" instead of "no result".

- lang:

  Language code.

## Value

Character vector, one text per set, e.g. `"No result (< LLOQ)"`.

# Is a Signal at or Below the Background Usable?

Is a Signal at or Below the Background Usable?

## Usage

``` r
blank_usable(log_scale, at_blank = "range")
```

## Arguments

- log_scale:

  Logical; `TRUE` if the model is fitted on log10 scales.

- at_blank:

  Rule for such a signal (see
  [`blank_rules()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/blank_rules.md)).

## Value

`TRUE` if a well with OD \<= 0 is inverted like any other.

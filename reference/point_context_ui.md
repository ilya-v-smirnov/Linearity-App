# A Standard Point in the Dialog of Exclusion

What the dialog of a standard point says besides the point: the
back-calculated concentration and the bias of the well against the limit
of its level (the criterion of a well), the status of its level (the
criteria of a level, see
[`level_status_text()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/level_status_text.md))
and, before an exclusion, what it leaves to the level: no result, or a
single result judged by its bias alone or not accepted, by the rule for
a lost replicate.

## Usage

``` r
point_context_ui(result, key, excluded, lang)
```

## Arguments

- result:

  Output of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- key:

  Well ID.

- excluded:

  `TRUE` if the well is excluded (the dialog restores it).

- lang:

  Language code.

## Value

A list of shiny tags (possibly empty).

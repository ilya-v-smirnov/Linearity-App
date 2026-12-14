# Menu of the Example Analyses

Menu of the Example Analyses

## Usage

``` r
demo_menu_ui(ns, lang)
```

## Arguments

- ns:

  Namespace function of the import module.

- lang:

  Language code.

## Value

A drop-down button with an entry per example (see
[`demo_analyses()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/demo_analyses.md)),
each an action link `demo_<id>`; `NULL` without examples.

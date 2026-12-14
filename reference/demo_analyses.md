# Example Analyses

The analyses offered in the menu of the Data import step, listed in
`inst/examples/demos.yml`: a new example needs its file in
`inst/examples` and an entry with its `id`, `file` and `title` in each
language.

## Usage

``` r
demo_analyses(lang = "en")
```

## Arguments

- lang:

  Language code.

## Value

A list, each element with `id`, `path` and `title`.

# Default Background Roles

The wash-buffer blanks; without them the zero calibrators. Negative
controls are used by default only when the plate has neither (files of
earlier versions, where `NC` meant the blank). The chromogen blanks and
the blank samples are subtracted only when chosen.

## Usage

``` r
default_background(type)
```

## Arguments

- type:

  Vector of well types.

## Value

A role (see
[`background_roles()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_roles.md)),
or `character(0)` without background wells.

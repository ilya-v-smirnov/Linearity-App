# Comparison of the Background Roles

The wells of every background role on the plate, whether ticked or not,
compared by a one-way ANOVA with Tukey's HSD, so that the user can see
whether the roles differ before choosing the wells subtracted. Wells
without an OD and wells excluded by the user are left out of the test.
Only roles with at least two wells take part; with fewer than two such
roles, or without scatter within the roles, there is no test.

## Usage

``` r
background_comparison(bg)
```

## Arguments

- bg:

  The `background` element of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md)
  (see
  [`background_summary()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_summary.md)).

## Value

`NULL` with fewer than two background roles on the plate (the design
does not plan a comparison); otherwise a list with `roles` (the roles of
the plate, in the order of
[`background_roles()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_roles.md)),
`points` (`role`, `key`, `OD`, `excluded`: the wells with an OD),
`summary` (`role`, `n`, `mean`, `sd` of the wells in the test), `pairs`
(`role1`, `role2`, `diff`, `p`, `stars`; all pairs of the roles tested,
`NULL` without a test), `untested` (roles with fewer than two wells) and
`status` (`"ok"`, `"too_few"`: fewer than two roles with two wells, or
`"no_variance"`).

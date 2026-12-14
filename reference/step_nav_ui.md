# Buttons Leading Through the Steps

A bar under the steps with the buttons Back and Next (also Alt+Left and
Alt+Right). They go through the tabs of the steps and their sub-tabs, at
any depth, in order, skipping the sub-tabs hidden by the design of the
experiment; the order is read from the page at each click (see
`step-nav.js`), so that it follows the sub-tabs shown and hidden by the
server. Help is not a step.

## Usage

``` r
step_nav_ui(lang)
```

## Arguments

- lang:

  Language code.

## Value

A shiny tag.

# Carry the Values of a Layer to a New Layout

When the layout is built again from its parameters, the values follow
the code of the well (the first replicate of `X3`, the second well of
`S1`). Those whose code is not on the new layout are kept in `memory`
and come back with it, e.g. while a number of samples is being typed.

## Usage

``` r
carry_values(values, from, to, memory = character(0))
```

## Arguments

- values:

  Character matrix of values.

- from, to:

  The layouts before and after.

- memory:

  Values by code and replicate (named character vector) from earlier
  calls.

## Value

A list with the new `values` and `memory`.

# Problems Found in Input Data

Problems are kept as a list of records with `severity` (`"error"` or
`"warning"`), `location` (a `lin_message` or `NULL`) and `message` (a
`lin_message`). See
[`problems_table()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/problems_table.md)
for display.

## Usage

``` r
empty_problems()

add_problem(problems, severity, location, key, ...)
```

## Arguments

- problems:

  A list of problems.

- severity:

  `"error"` or `"warning"`.

- location:

  A `lin_message` describing the location, or `NULL`.

- key, ...:

  Message key and parameters.

## Value

`empty_problems()` returns an empty list, `add_problem()` the list with
a new problem.

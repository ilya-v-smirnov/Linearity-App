# Values of a Parsed Analysis File

Each returns the default when the value is missing (or `null`) and stops
with a `lin_error` naming the field when it is not of the kind expected.

## Usage

``` r
json_field(x, name, default, valid)

json_text(x, name, default)

json_number(x, name, default)

json_flag(x, name)

json_choice(x, name, choices, default)

json_strings(x, name)

json_list(x, name)
```

## Arguments

- x:

  A list read from JSON.

- name:

  Name of the field.

- default:

  Value of a missing field.

- choices:

  Codes allowed.

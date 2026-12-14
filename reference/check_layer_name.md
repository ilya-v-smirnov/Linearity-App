# Check the Name of a New Layer

The name becomes the name of a column and of a sheet: up to 31
characters, none of `[ ] : * ? / \`, not a column of the app and not the
name of another layer (whatever the case of the letters).

\[ \]: R:%20

## Usage

``` r
check_layer_name(name, existing = character(0))
```

## Arguments

- name:

  Name typed by the user.

- existing:

  Names of the layers of the template.

## Value

The name without surrounding spaces; an error when it cannot be used.

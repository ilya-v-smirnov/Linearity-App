# Translatable Messages and Errors

Calculation functions return warnings as `lin_message` objects and
signal errors of class `lin_error`. Both keep the dictionary key and
parameters, so the interface can show them in the selected language; the
English text is used for the console.

## Usage

``` r
lin_message(key, ...)

lin_abort(key, ..., .fields = list())
```

## Arguments

- key:

  Dictionary key.

- ...:

  Placeholder values.

- .fields:

  Additional fields of the condition (e.g. `problems`).

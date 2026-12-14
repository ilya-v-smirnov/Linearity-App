# Run an Expression and Show Errors as Validation Messages

Errors are shown as grey text in the outputs instead of red error
messages.

## Usage

``` r
with_validation(expr, key, lang)
```

## Arguments

- expr:

  Expression to evaluate.

- key:

  Dictionary key of the message template (with a `{message}`
  placeholder).

- lang:

  Language code.

## Value

Value of `expr`.

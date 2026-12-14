# Wells, Exclusions, Criteria and Messages of an Analysis File

The wells are stored by columns with their type, so that an empty column
of numbers stays numeric; the exclusions as the well with the code of
the reason (`"other"` with a `text` for a reason typed by the user); the
messages (problems of the source file) as their key and parameters (see
[`lin_message()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/lin_messages.md)),
to be shown in any language.

## Usage

``` r
encode_wells(data)

decode_wells(x)

encode_exclusions(ex, lang = "en")

decode_exclusions(x, lang = "en")

decode_criteria(x)

encode_message(m)

decode_message(x)
```

## Arguments

- data:

  Data of the wells.

- x:

  The parsed or the encoded value.

- ex:

  Exclusions (`key` and `reason`, the text in the language of the app).

- lang:

  Language code.

- m:

  A `lin_message`, or `NULL`.

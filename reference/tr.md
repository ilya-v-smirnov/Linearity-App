# Translate a Text

Translate a Text

## Usage

``` r
tr(key, lang = "en", ...)
```

## Arguments

- key:

  Dictionary key, e.g. `"tab.results"`.

- lang:

  Language code (see
  [`supported_languages()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/supported_languages.md)).

- ...:

  Values for `{placeholders}` in the text.

## Value

The translated text. Missing keys fall back to English, then to the key
itself.

## Examples

``` r
tr('tab.results', 'ru')
#> [1] "Результаты"
tr('error.mandatory_column', 'en', column = 'OD')
#> [1] "Mandatory OD column is missing"
```

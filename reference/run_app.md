# Run the Linearity App

Run the Linearity App

## Usage

``` r
run_app(lang = "en", ...)
```

## Arguments

- lang:

  Default interface language (see
  [`supported_languages()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/supported_languages.md)).
  It can be changed in the app or with the URL parameter `?lang=ru`.

- ...:

  Options passed to
  [`shiny::shinyApp()`](https://rdrr.io/pkg/shiny/man/shinyApp.html),
  e.g. `port` or `launch.browser`.

## Value

A shiny app object.

## Examples

``` r
if (interactive()) {
    run_app(lang = 'ru')
}
```

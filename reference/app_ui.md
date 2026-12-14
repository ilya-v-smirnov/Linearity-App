# Application User Interface

Every step of the analysis is a tab with its own sidebar of parameters
(left) and the results of these parameters (right).

## Usage

``` r
app_ui(request, default_lang = "en")
```

## Arguments

- request:

  A shiny request.

- default_lang:

  Language used when the URL has no `lang` parameter.

## Value

A shiny UI.

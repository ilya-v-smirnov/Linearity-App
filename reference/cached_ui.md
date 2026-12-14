# User Interface Built Once per Language

The page depends on the request only through its language, and building
it takes a noticeable time. The interface is built at the first request
in a language and reused for the next ones, so that opening the page,
and repeated requests such as health checks, do not keep R busy.

## Usage

``` r
cached_ui(default_lang = "en")
```

## Arguments

- default_lang:

  Language used when the URL has no `lang` parameter.

## Value

A function of the request that returns the shiny UI.

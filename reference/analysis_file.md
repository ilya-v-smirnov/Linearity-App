# Analysis File

A run saved from the Report step and restored on the Data import step: a
JSON file with the wells as imported (so that the source file is not
needed), the problems found in the source file, the type of analysis
with its custom criteria, the analyte, the background, the curve, the
exclusions with their reasons, the handling outside the range, the
rounding, the fields of the report and the comments. The template is not
a part of it.

## Usage

``` r
analysis_format()

write_analysis(state, file, lang = "en")

read_analysis(path, lang = "en")
```

## Arguments

- state:

  The run: a list as returned by `read_analysis()` (see
  [`collect_analysis()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/collect_analysis.md)).

- file, path:

  Path of the file.

- lang:

  Language of the app: of the reasons of the exclusions given to or
  returned by these functions.

## Value

`read_analysis()` returns a list with `app_version`, `saved`, `source`
(`name` and `md5` of the source file), `data` (validated, with the
attribute `problems`), `type`, `criteria` (a `lin_criteria` object for a
custom type, otherwise `NULL`), `analyte`, `background`, `curve`,
`options`, `rounding`, `view`, `report` and `check`; it stops with a
`lin_error` when the file is not a valid analysis.

## Details

Nothing in the file depends on the language of the app: the choices are
stored as codes, the default titles of the axes are left out (`null`),
and a standard reason of an exclusion is stored by its code.

The file comes from the user: JSON holds no code (unlike an `.rds`
file), every choice is checked against its codes and the wells are
validated as those of a data file. A value that is missing takes its
default.

The `check` of the file holds the main results of the run (see
[`analysis_check()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_check.md)):
a version of the app that calculates otherwise is noticed when the file
is read.

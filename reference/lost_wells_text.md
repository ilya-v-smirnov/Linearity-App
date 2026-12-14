# Lost Wells of a Standard Level as Text

Lost Wells of a Standard Level as Text

## Usage

``` r
lost_wells_text(lost, lang = "en")
```

## Arguments

- lost:

  The wells of a level without a back-calculated concentration (an
  element of `lost` of
  [`assess_standards()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_standards.md)).

- lang:

  Language code.

## Value

One string: `well: reason` for each well, joined by semicolons (the
reason given by the user for an exclusion, the codes of
[`inverse_reason()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/inverse_reason.md)
for a failed inverse); empty without lost wells.

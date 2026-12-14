# Substitution of Values Below the Limit of Detection

Exploratory values for the sample wells whose signal cannot be told from
the background (see
[`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md)):

## Usage

``` r
substitution_methods()
```

## Value

Character vector of codes.

## Details

- `"none"`: no value;

- `"lod_sqrt2"`: LOD / sqrt(2), and `"lod_half"`: LOD / 2 (Hornung and
  Reed, 1990: LOD / sqrt(2) for data of moderate skewness, geometric SD
  below 3; LOD / 2 for highly skewed data); they need a limit of
  detection (see
  [`detection_limit()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/detection_limit.md));

- `"fixed"`: a value chosen by the user (by default 0).

Each is a concentration in the well, multiplied by the dilution factor
like the values from the curve. The fixed value is given to the wells
with OD at or below the blank, the values from the LOD to the wells
below the LOD (see
[`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md)).

# Settings of the Steps as Arguments of calculate()

The choices of the standard curve step (`curve_settings()`) and of the
values outside the range (`quant_options()`) as the arguments of
[`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).
The modules and the check of an analysis file (see
[`analysis_result()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_check.md))
use the same functions, so that a restored run is checked with what the
app calculates.

## Usage

``` r
curve_settings(x, mode, roles)

quant_options(x)
```

## Arguments

- x:

  The values of the inputs: the input of the module or the part
  (`curve`, `options`) of an analysis file.

- mode:

  `"subtract"` or `"none"`.

- roles:

  Background roles chosen.

## Value

Lists: `model`, `background`, `subtract`, `at_blank`, `weights` and
`interval`; `explore`, `extrapolate`, `lod`, `substitution`,
`fixed_value` and `inputs` (the values of the inputs, for the file).

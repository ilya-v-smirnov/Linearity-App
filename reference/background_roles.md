# Roles of Background Wells

- `blank`: wash-buffer blank (plate codes `B`, `BLANK`);

- `chromogen_blank`: chromogen blank (plate code `CB`);

- `blank_sample`: blank sample, matrix without analyte (plate code
  `BS`);

- `zero`: zero calibrator (plate codes `Z`, `ZERO`, `S0`);

- `NC`: negative control (plate code `NC`).

## Usage

``` r
background_roles()
```

## Value

Character vector of well types.

## Details

The roles are kept apart: the wells subtracted as background are chosen
explicitly (see
[`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md),
argument `background`), and roles are combined only when the method says
so. None of them is a calibrator of the fit. By default only the
wash-buffer blank, the zero calibrator or the negative control is
subtracted (see
[`default_background()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/default_background.md)).

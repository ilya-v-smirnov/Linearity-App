# Rules for a Signal at or Below the Background

How a well whose background-subtracted OD is zero or negative is treated
by the models fitted on the original OD scale (on log10 scales such a
well has no inverse in any case). The same rule applies to the
calibrators and to the quality controls and samples:

## Usage

``` r
blank_rules()
```

## Value

Character vector of rule codes.

## Details

- `"range"`: like any other OD, through the inverse of the curve and the
  calibration range;

- `"exclude"`: not reportable; calibrators with such an OD are left out
  of the fit (flag `"OD <= blank"`), quality controls and samples get
  the flag `"OD <= blank"` and no concentration.

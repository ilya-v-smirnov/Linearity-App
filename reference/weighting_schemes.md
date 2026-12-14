# Weighting Schemes

- `none`: unweighted least squares;

- `1/y`, `1/y2`: weights 1/OD and 1/OD^2 (mean OD of the level);

- `1/x`, `1/x2`: weights 1/conc and 1/conc^2;

- `power`: 1/OD^theta, where theta is estimated from the variances of
  replicates on the scale of the residuals of the model (variance
  function var = k \* mean^theta, the mean on the OD scale): the
  variance of OD for the models on the OD scale, of log10(OD) for the
  log-log models, so that a constant CV gives theta near 2 on the OD
  scale and near 0 on log scales. Equal weights (theta = 0) are used,
  with a note, when fewer than three levels have replicates or when
  their mean signals are indistinguishable (the slope is then not
  determined).

## Usage

``` r
weighting_schemes()
```

## Value

Character vector of weighting codes.

## Details

Weights are normalised to a mean of 1.

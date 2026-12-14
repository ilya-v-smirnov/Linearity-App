# Renumber Samples of a Layout in the Order of Filling

A sample is the set of wells with one code (`Xk`, or a temporary code
`X.k` of a new sample); the samples are numbered `X1...XN` in the order
of filling of their first well, so the replicates keep one code. The
no-capture controls with a sample (`NCC-Xk`) follow the number of their
sample; those of a sample no longer on the layout are emptied.

## Usage

``` r
renumber_samples(grid, by = "column")
```

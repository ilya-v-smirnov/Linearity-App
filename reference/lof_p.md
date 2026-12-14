# Zone and Text of a Lack-of-Fit p-Value

Zone and Text of a Lack-of-Fit p-Value

## Usage

``` r
lof_zone(p)

lof_p_text(p)
```

## Arguments

- p:

  The p-value of the lack-of-fit test.

## Value

`lof_zone()`: `"poor"` (up to 0.05), `"fair"` (up to 0.10) or `"good"`.
`lof_p_text()`: the p-value with two significant digits, or `"< 0.001"`.

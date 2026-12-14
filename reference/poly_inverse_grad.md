# Gradient of log(Concentration) of a Polynomial Inverse

For a root u of a + b u + c u^2 = y (implicit differentiation, with the
local slope s = b + 2 c u): du/da = -1/s, du/db = -u/s, du/dc = -u^2/s,
du/dy = 1/s. Unlike a numerical gradient with a fixed step, it does not
depend on the units of concentration, whose change rescales b and c.

## Usage

``` r
poly_inverse_grad(fit, conc)
```

## Arguments

- fit:

  A `lin_fit` object of a polynomial model.

- conc:

  A back-calculated concentration (\> 0).

## Value

A list with `par` (gradient over `fit$par`, in its order) and `y`
(derivative over the OD on the scale of the fit); `NULL` where the slope
is zero (the vertex of a parabola, a flat line): no interval there.

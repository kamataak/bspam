# Summarize a fitted bspam model

Prints the calibrated task parameters and population-level
hyperparameters from an object of class `"fit.model"`.

## Usage

``` r
# S3 method for class 'fit.model'
summary(object, digits = 4, ...)
```

## Arguments

- object:

  A fitted model object of class `"fit.model"`, typically returned by
  [`fit.model`](https://kamataak.github.io/bspam/reference/fit.model.md).

- digits:

  Integer passed to the table-printing method. The current
  implementation formats reported parameter estimates to three decimal
  places before printing. Default is `4`.

- ...:

  Additional arguments for the summary method. Currently not used.

## Value

Invisibly returns `NULL` after printing the model summary.

## Details

The printed output first reports the first four calibrated task
parameters, corresponding to `a`, `b`, `alpha`, and `beta`. It then
reports `vartau`, the variance of the latent speed component, and `rho`,
the correlation between latent accuracy and speed.

## See also

[`fit.model`](https://kamataak.github.io/bspam/reference/fit.model.md)
and
[`summary.fit.model.testlet`](https://kamataak.github.io/bspam/reference/summary.fit.model.testlet.md).

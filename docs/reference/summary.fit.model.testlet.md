# Summarize a fitted testlet model

Prints the estimated sub-task parameters and population-level
hyperparameters from an object of class `"fit.model.testlet"`.

## Usage

``` r
# S3 method for class 'fit.model.testlet'
summary(object, digits = 4, ...)
```

## Arguments

- object:

  A fitted testlet-model object of class `"fit.model.testlet"`,
  typically returned by
  [`fit.model.testlet`](https://kamataak.github.io/bspam/reference/fit.model.testlet.md)
  or by
  [`fit.model`](https://kamataak.github.io/bspam/reference/fit.model.md)
  with `testlet = TRUE`.

- digits:

  Integer passed to the table-printing method. The current
  implementation formats reported parameter estimates to three decimal
  places before printing. Default is `4`.

- ...:

  Additional arguments for the summary method. Currently not used.

## Value

Invisibly returns `NULL` after printing the model summary.

## Details

The printed output first reports the first four estimated sub-task
parameters from the fitted model. It then prints `sigma`, `gamma1`,
`gamma2`, `rho.theta`, and `rho.testlet`.

## See also

[`fit.model.testlet`](https://kamataak.github.io/bspam/reference/fit.model.testlet.md)
and
[`fit.model`](https://kamataak.github.io/bspam/reference/fit.model.md).

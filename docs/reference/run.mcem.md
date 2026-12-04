# Fit the speed-accuracy model by Monte Carlo EM

Lower-level routine for estimating parameters of the task-level
speed-accuracy psychometric model using the Monte Carlo EM (MCEM)
algorithm described in Potgieter et al. (2017). Most users should use
[`fit.model`](https://kamataak.github.io/bspam/reference/fit.model.md),
which provides the main model-fitting interface.

## Usage

``` r
run.mcem(
  Y,
  logT10,
  N,
  I,
  k.in = 5,
  reps.in = 50,
  ests.in = NA,
  verbose = FALSE
)
```

## Arguments

- Y:

  Numeric matrix of observed accuracy counts with persons in rows and
  tasks in columns. Missing values are allowed.

- logT10:

  Numeric matrix of completion times with the same dimensions as `Y`.
  Values are natural-log completion times standardized to 10 task units.
  In oral reading fluency (ORF) applications, this is the natural
  logarithm of reading time per 10 words. Missing values are allowed.

- N:

  Numeric vector giving the maximum possible count for each task. In the
  ORF assessment context, this is the number of words in each passage.

- I:

  Numeric value giving the number of tasks, corresponding to the number
  of columns in `Y` and `logT10`.

- k.in:

  Numeric value or vector specifying the number of Monte Carlo
  imputations used at each stage of the MCEM procedure. Default is `5`.

- reps.in:

  Numeric value or vector specifying the number of MCEM iterations
  associated with each value of `k.in`. Values of approximately 50 to
  100 are generally recommended. Default is `50`.

- ests.in:

  Optional list containing initial values for the model parameters. If
  initial values are not supplied, they are generated internally using
  the method-of-moments procedure.

- verbose:

  Logical. If `TRUE`, progress information is printed. Default is
  `FALSE`.

## Value

A list containing the estimated task and population-level parameters,
including `a`, `b`, `alpha`, `beta`, `vartau`, and `rho`.

## Details

The model jointly describes task accuracy and completion time through
two correlated latent person variables. For each task, the count
component is parameterized by accuracy parameters `a` and `b`, and the
time component is parameterized by `alpha` and `beta`. The
population-level parameters include `vartau`, the variance of the latent
speed component, and `rho`, the correlation between the latent accuracy
and speed components.

The MCEM algorithm alternates between Monte Carlo imputation of the
latent person variables and updates of the task and population-level
parameters. The arguments `k.in` and `reps.in` may be vectors, allowing
the number of Monte Carlo imputations to change across stages of the
algorithm.

This function expects the wide-format matrices used internally by bspam.
Users with long-format response data should generally call
[`fit.model`](https://kamataak.github.io/bspam/reference/fit.model.md)
directly or first prepare the data using
[`prep`](https://kamataak.github.io/bspam/reference/prep.md).

## References

Potgieter, C. J., Kamata, A., & Kara, Y. (2017). An EM algorithm for
estimating an oral reading speed and accuracy model. *arXiv preprint
arXiv:1705.10446*. <https://arxiv.org/abs/1705.10446>

## See also

[`fit.model`](https://kamataak.github.io/bspam/reference/fit.model.md)
for the main model-fitting interface and
[`prep`](https://kamataak.github.io/bspam/reference/prep.md) for
preparing response data.

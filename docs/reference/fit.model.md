# Fit the speed-accuracy psychometric model

This is the main interface function for estimating parameters of the
speed-accuracy psychometric model for repeatedly measured count outcome
data. The model jointly describes task accuracy and completion time.
Model parameters can be estimated using the Monte Carlo EM (MCEM)
algorithm described in Potgieter et al. (2017) or a fully Bayesian
approach described in Kara et al. (2020).

## Usage

``` r
fit.model(
  data = NA,
  person.id = "",
  task.id = "",
  sub.task.id = "",
  max.counts = "",
  obs.counts = "",
  time = "",
  k.in = 5,
  reps.in = 50,
  ests.in = NA,
  est = "mcem",
  se = "none",
  verbose = FALSE,
  testlet = FALSE
)
```

## Arguments

- data:

  A data frame containing the response data or an object created by
  [`prep`](https://kamataak.github.io/bspam/reference/prep.md). When a
  prepared-data object is supplied, the column-name arguments
  `person.id`, `task.id`, `max.counts`, `obs.counts`, and `time` should
  be left unspecified.

- person.id:

  Quoted variable name in `data` identifying persons.

- task.id:

  Quoted variable name in `data` identifying tasks. In the ORF
  assessment context, this is the passage identifier.

- sub.task.id:

  Quoted variable name in `data` identifying sub-tasks. In the ORF
  assessment context, this is the sentence identifier. This argument is
  required when `testlet = TRUE`.

- max.counts:

  Quoted variable name in `data` giving the maximum possible count for
  each task. In the ORF assessment context, this is the number of words
  in the passage or sentence.

- obs.counts:

  Quoted variable name in `data` giving the observed number of
  successful outcomes for each task. In the ORF assessment context, this
  is the number of words read correctly.

- time:

  Quoted variable name in `data` giving the completion time, in seconds,
  for each task.

- k.in:

  Numeric value or vector indicating the number of Monte Carlo
  imputations used in the MCEM algorithm. Default is `5`.

- reps.in:

  Numeric value or vector indicating the number of Monte Carlo EM
  iterations. Default is `50`.

- ests.in:

  An optional list containing initial values for the model parameters.
  If initial values are not supplied, they are generated internally
  using the method-of-moments procedure.

- est:

  Character string specifying the estimation method. Available options
  are `"mcem"` and `"bayes"`. Default is `"mcem"`.

- se:

  Character string specifying the method used to obtain standard errors
  for MCEM parameter estimates. Available options are `"none"`,
  `"analytic"`, and `"bootstrap"`. Default is `"none"`.

- verbose:

  Logical. If `TRUE`, a summary of the fitted model is printed. Default
  is `FALSE`.

- testlet:

  Logical. If `TRUE`, a sub-task-level testlet model is fitted using
  [`fit.model.testlet`](https://kamataak.github.io/bspam/reference/fit.model.testlet.md).
  In the ORF assessment context, this models sentences nested within
  passages. Default is `FALSE`.

## Value

Invisibly returns a fitted model object. For task-level analyses, the
returned object has class `"fit.model"` and contains `task.param`, with
estimated task parameters, and `hyper.param`, with estimated
population-level parameters. Standard-error columns are included when
applicable. When `testlet = TRUE`, an object of class
`"fit.model.testlet"` is returned containing the estimated sub-task and
testlet-model parameters.

## Details

In the oral reading fluency (ORF) assessment context, tasks correspond
to reading passages, accuracy is represented by the number of words read
correctly, and speed is represented by reading time.

For task-level analyses (`testlet = FALSE`), `fit.model()` estimates
task parameters for the accuracy and time components together with
population-level parameters describing the latent speed-accuracy
distribution.

The function accepts either raw long-format data or data previously
prepared with
[`prep`](https://kamataak.github.io/bspam/reference/prep.md). When raw
data are supplied, the relevant columns are identified through the
column-name arguments. When a `prep` object is supplied, the
standardized data stored in that object are used directly.

With `est = "mcem"`, model parameters are estimated by Monte Carlo EM.
Standard errors may optionally be obtained using the method specified by
`se`. With `est = "bayes"`, model parameters are estimated using the
Bayesian implementation.

When `testlet = TRUE`, the function fits the sentence-level testlet
model through
[`fit.model.testlet`](https://kamataak.github.io/bspam/reference/fit.model.testlet.md)
rather than the task-level model.

## References

Potgieter, C. J., Kamata, A., & Kara, Y. (2017). An EM algorithm for
estimating an oral reading speed and accuracy model. *arXiv preprint
arXiv:1705.10446*. <https://arxiv.org/abs/1705.10446>

Kara, Y., Kamata, A., Potgieter, C. J., & Nese, J. F. T. (2020).
Estimating model-based oral reading fluency: A Bayesian approach with a
binomial-lognormal joint latent model. *Educational and Psychological
Measurement, 80*(5), 847-869.
[doi:10.1177/0013164419900208](https://doi.org/10.1177/0013164419900208)

## See also

[`prep`](https://kamataak.github.io/bspam/reference/prep.md) for
preparing response data,
[`scoring`](https://kamataak.github.io/bspam/reference/scoring.md) for
estimating person scores, and
[`fit.model.testlet`](https://kamataak.github.io/bspam/reference/fit.model.testlet.md)
for fitting the sub-task-level testlet model.

## Examples

``` r
# \donttest{
MCEM_run <- fit.model(
  data = passage2,
  person.id = "id.student",
  task.id = "id.passage",
  max.counts = "numwords.pass",
  obs.counts = "wrc",
  time = "sec",
  k.in = 5,
  reps.in = 50,
  est = "mcem"
)
# }
```

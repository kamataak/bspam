# Fit the speed-accuracy testlet model

Fits a sub-task-level speed-accuracy psychometric model that accounts
for the nesting of sub-tasks within tasks. In oral reading fluency (ORF)
applications, sub-tasks correspond to sentences and tasks correspond to
passages.

## Usage

``` r
fit.model.testlet(
  data = NULL,
  person.id = "",
  sub.task.id = "",
  obs.counts = "",
  time = "",
  task.id = "",
  max.counts = ""
)
```

## Arguments

- data:

  A data frame containing sub-task-level response data.

- person.id:

  Quoted variable name in `data` identifying persons.

- sub.task.id:

  Quoted variable name in `data` identifying sub-tasks. In the ORF
  assessment context, this is the sentence identifier.

- obs.counts:

  Quoted variable name in `data` giving the observed number of
  successful outcomes for each sub-task. In the ORF assessment context,
  this is the number of words read correctly in the sentence.

- time:

  Quoted variable name in `data` giving the completion time, in seconds,
  for each sub-task.

- task.id:

  Quoted variable name in `data` identifying the task to which each
  sub-task belongs. In the ORF assessment context, this is the passage
  identifier.

- max.counts:

  Quoted variable name in `data` giving the maximum possible count for
  each sub-task. In the ORF assessment context, this is the number of
  words in the sentence.

## Value

An object of class `"fit.model.testlet"` containing:

- `task.param`:

  A data frame containing the estimated sub-task parameters `a`, `b`,
  `alpha`, and `beta`, together with `task.id` and `sub.task.id`.

- `hyper.param`:

  A data frame containing the estimated population-level parameters
  `sigma`, `gamma1`, `gamma2`, `rho.theta`, and `rho.testlet`.

- `Y`:

  The person-by-sub-task observed count matrix used for calibration.

- `logT10`:

  The person-by-sub-task matrix of natural-log completion times
  standardized to 10 units.

- `N`:

  The vector of maximum counts for the sub-tasks.

## Details

The model jointly describes accuracy and completion time at the sentence
level while incorporating passage-level testlet effects. It estimates
sentence parameters together with population-level parameters describing
the latent accuracy, speed, and testlet components.

`fit.model.testlet()` is the sub-task-level calibration routine used by
[`fit.model`](https://kamataak.github.io/bspam/reference/fit.model.md)
when `testlet = TRUE`. The input data are converted to
person-by-sub-task count and time structures, with completion times
expressed as natural-log time standardized to 10 units.

The model includes sentence-level accuracy parameters `a` and `b`,
sentence-level time parameters `alpha` and `beta`, and passage-level
testlet effects for the accuracy and speed components. Population-level
parameters include `sigma`, `gamma1`, `gamma2`, `rho.theta`, and
`rho.testlet`.

Each task must be represented by observations from at least two persons.
If a task is represented by only one person, or if required column names
are not supplied, the function stops the calibration procedure and
returns without a fitted model.

## See also

[`fit.model`](https://kamataak.github.io/bspam/reference/fit.model.md)
for the main model-fitting interface and
[`prep`](https://kamataak.github.io/bspam/reference/prep.md) for
preparing task- or sub-task-level response data.

## Examples

``` r
# \donttest{
fit_testlet <- fit.model.testlet(
  data = sentence.level.data,
  person.id = "id.student",
  sub.task.id = "id.sentence",
  obs.counts = "wrc",
  time = "sec",
  task.id = "id.passage",
  max.counts = "numwords.sent"
)
# }
```

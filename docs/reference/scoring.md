# Estimate person scores from a calibrated speed-accuracy model

This is the main interface function for estimating person-level scores
from a calibrated speed-accuracy psychometric model. It estimates latent
accuracy and speed scores using likelihood-based methods, including
maximum likelihood estimation (MLE), maximum a posteriori estimation
(MAP), and expected a posteriori estimation (EAP), or a fully Bayesian
approach.

## Usage

``` r
scoring(
  calib.data = NA,
  data = NA,
  person.id = "",
  task.id = "",
  sub.task.id = "",
  occasion = "",
  group = "",
  max.counts = "",
  obs.counts = "",
  time = "",
  cens = "",
  cases = NULL,
  est = "map",
  se = "analytic",
  failsafe = 0,
  bootstrap = 100,
  external = NULL,
  type = "general",
  censoring = FALSE,
  testlet = FALSE
)
```

## Arguments

- calib.data:

  A fitted calibration object obtained from
  [`fit.model`](https://kamataak.github.io/bspam/reference/fit.model.md).
  This should be an object of class `"fit.model"` or
  `"fit.model.testlet"`, depending on the scoring model being used.

- data:

  A data frame containing response data or an object created by
  [`prep`](https://kamataak.github.io/bspam/reference/prep.md). When raw
  data are supplied, the relevant columns are identified using the
  column-name arguments below.

- person.id:

  Quoted variable name in `data` identifying persons.

- task.id:

  Quoted variable name in `data` identifying tasks. In the ORF
  assessment context, this is the passage identifier.

- sub.task.id:

  Quoted variable name in `data` identifying sub-tasks. In the ORF
  assessment context, this is the sentence identifier. This argument is
  required when `testlet = TRUE`.

- occasion:

  Quoted variable name in `data` identifying measurement occasions. If
  not supplied, a single occasion is assumed.

- group:

  Quoted variable name in `data` identifying groups. If not supplied, a
  single group is assumed.

- max.counts:

  Quoted variable name in `data` giving the maximum possible count for
  each task or sub-task. In the ORF assessment context, this is the
  number of words in the passage or sentence.

- obs.counts:

  Quoted variable name in `data` giving the observed number of
  successful outcomes. In the ORF assessment context, this is the number
  of words read correctly.

- time:

  Quoted variable name in `data` giving the observed completion time, in
  seconds.

- cens:

  Quoted variable name in `data` containing censoring indicators, where
  `1` indicates a censored observation and `0` indicates a fully
  observed response. This argument is used when `censoring = TRUE` or
  `testlet = TRUE`.

- cases:

  Optional set of person-by-occasion cases for which scores are
  requested. If `NULL`, scores are estimated for all available cases in
  `data`.

- est:

  Character string specifying the scoring estimator. Available options
  are `"mle"`, `"map"`, `"eap"`, and `"bayes"`. Default is `"map"`.

- se:

  Character string specifying the standard-error method for non-censored
  scoring. Available options are `"analytic"` and `"bootstrap"`. Default
  is `"analytic"`.

- failsafe:

  Numeric value specifying the number of additional attempts allowed
  when a bootstrap calculation fails for a case. Values from `0` to `50`
  may be used. Default is `0`.

- bootstrap:

  Numeric value specifying the number of bootstrap replications when
  `se = "bootstrap"`. Default is `100`.

- external:

  An optional vector of task identifiers used to define the tasks for
  model-based score calculation. If `NULL`, model-based outcomes are
  calculated using the tasks assigned to or observed for each person. If
  supplied, the specified calibrated tasks are used instead.

- type:

  Character string specifying the output type. If `"general"`, latent
  accuracy and speed scores and related model-based outcomes are
  returned without WCPM. If `"orf"`, model-based WCPM is additionally
  returned. Default is `"general"`.

- censoring:

  Logical. If `TRUE`, scoring accommodates censored task- or
  sub-task-level observations using the corresponding censoring model.
  Default is `FALSE`.

- testlet:

  Logical. If `TRUE`, sub-task-level scoring is performed using the
  testlet model. In the ORF assessment context, this corresponds to
  sentence-level observations nested within passages. Setting
  `testlet = TRUE` also activates the censoring-scoring pathway. Default
  is `FALSE`.

## Value

The returned object depends on the scoring procedure. For standard
analytic or Bayesian scoring without censoring, an object of class
`"scoring"` is returned containing person identifiers, descriptive
response information, estimated latent accuracy and speed scores, their
standard errors, and model-based outcomes appropriate to the selected
`type`.

With `se = "bootstrap"`, an object of class `"bootstrap"` is returned.
It contains `bootstrap.out`, with successfully estimated bootstrap
results, and `error_case`, identifying cases for which bootstrap
estimation was unsuccessful.

With censoring or testlet scoring, an object of class
`"scoring.censoring"` is returned containing the corresponding Bayesian
score estimates, posterior standard deviations, and model-based
outcomes.

## Details

In oral reading fluency (ORF) applications, the function can
additionally produce model-based words-correct-per-minute (WCPM) scores.
Scoring can be performed at the task level or, when a testlet model is
used, at the sub-task level while accounting for the nesting of
sentences within passages. Censored observations can also be
accommodated.

The calibration parameters supplied through `calib.data` are treated as
fixed when estimating person-level latent accuracy and speed scores. For
standard task-level scoring without censoring, `est` selects among MLE,
MAP, EAP, and fully Bayesian scoring.

When `se = "analytic"`, standard errors are obtained as part of the
standard scoring procedure. When `se = "bootstrap"`, case-level
parametric bootstrap calculations are performed, with the number of
replications controlled by `bootstrap`. The `failsafe` argument controls
how many additional attempts are made for a case when a bootstrap
calculation fails.

The `external` argument can be used to calculate model-based outcomes on
a specified set of calibrated tasks rather than on the tasks observed
for each person. This can be useful when scores are to be expressed on a
common task set.

When `censoring = TRUE`, censored and fully observed responses are
distinguished using the variable supplied through `cens`. When
`testlet = TRUE`, scoring is performed at the sub-task level using the
testlet model and the censoring-scoring pathway is activated
automatically.

## References

Kara, Y., Kamata, A., Potgieter, C. J., & Nese, J. F. T. (2020).
Estimating model-based oral reading fluency: A Bayesian approach.
*Educational and Psychological Measurement, 80*(5), 847-869.
[doi:10.1177/0013164419900208](https://doi.org/10.1177/0013164419900208)

Potgieter, C. J., Qiao, X., Kamata, A., & Kara, Y. (2024).
Likelihood-based estimation of model-derived oral reading fluency.
*Journal of Educational Measurement, 61*(3), 542-559.
[doi:10.1111/jedm.12404](https://doi.org/10.1111/jedm.12404)

Qiao, X., Evudottir, E., Potgieter, C. J., & Kamata, A. (2026).
Likelihood-based estimation of model-derived oral reading fluency under
overdispersed count-time data. *Measurement: Interdisciplinary Research
and Perspectives*.
[doi:10.1080/15366367.2026.2643183](https://doi.org/10.1080/15366367.2026.2643183)

## See also

[`fit.model`](https://kamataak.github.io/bspam/reference/fit.model.md)
for model calibration,
[`prep`](https://kamataak.github.io/bspam/reference/prep.md) for
preparing response data, and
[`summary.scoring`](https://kamataak.github.io/bspam/reference/summary.scoring.md)
for summarizing scoring results.

## Examples

``` r
WCPM_all <- scoring(
  calib.data = passage.calib.mcem,
  data = passage2,
  person.id = "id.student",
  occasion = "occasion",
  group = "grade",
  task.id = "id.passage",
  max.counts = "numwords.pass",
  obs.counts = "wrc",
  time = "sec",
  est = "map",
  se = "analytic",
  type = "general"
)
```

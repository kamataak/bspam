# Estimate person scores by likelihood-based methods

Lower-level routine for estimating person-level latent accuracy and
speed scores from a calibrated task-level speed-accuracy model using
likelihood-based approaches. The supported estimators are maximum
likelihood estimation (MLE), maximum a posteriori estimation (MAP), and
expected a posteriori estimation (EAP). Most users should use
[`scoring`](https://kamataak.github.io/bspam/reference/scoring.md),
which provides the main scoring interface.

## Usage

``` r
run.scoring(
  object,
  person.data,
  task.data,
  cases,
  perfect.cases,
  zero.cases,
  est = "map",
  lo = -12,
  hi = 12,
  q = 100,
  kappa = 1,
  external = NULL,
  type = NULL
)
```

## Arguments

- object:

  A fitted calibration object of class `"fit.model"`, typically obtained
  from
  [`fit.model`](https://kamataak.github.io/bspam/reference/fit.model.md).

- person.data:

  A long-format data frame containing the standardized person response
  data used for scoring.

- task.data:

  A data frame containing calibrated task parameters, including `a`,
  `b`, `alpha`, `beta`, `task.id`, and `max.counts`.

- cases:

  A one-column data frame containing the person-by-occasion identifiers
  to be scored, typically created by
  [`get.cases`](https://kamataak.github.io/bspam/reference/get.cases.md).

- perfect.cases:

  A data frame identifying person-by-occasion cases with perfect
  observed accuracy.

- zero.cases:

  A data frame identifying person-by-occasion cases with zero observed
  correct counts.

- est:

  Character string specifying the estimator. Available options are
  `"mle"`, `"map"`, and `"eap"`. Default is `"map"`.

- lo:

  Numeric lower bound used in the numerical scoring procedures. Default
  is `-12`.

- hi:

  Numeric upper bound used in the numerical scoring procedures. Default
  is `12`.

- q:

  Numeric value controlling the number of quadrature points used for EAP
  scoring. Default is `100`.

- kappa:

  Numeric tuning parameter retained for compatibility with the scoring
  workflow. Default is `1`.

- external:

  Optional vector of calibrated task identifiers used to calculate
  model-based outcomes on a common task set. If `NULL`, model-based
  outcomes are calculated using the tasks observed for each person.

- type:

  Character string specifying the output type. If `"general"`, latent
  scores and model-based count and time outcomes are returned without
  WCPM. If `"orf"`, observed and model-based WCPM variables are
  additionally returned.

## Value

Invisibly returns an object of class `"scoring"`. The object contains
one row per scored person-by-occasion case, with identifiers,
descriptive observed-data summaries, estimated latent accuracy and speed
scores, corresponding standard errors, and model-based outcomes. When
`type = "orf"`, observed and model-based WCPM variables are also
included.

## Details

The calibration parameters in `object` and `task.data` are treated as
fixed while person-level latent accuracy and speed scores are estimated.
The function computes observed count and time summaries for each
person-by-occasion case and applies the estimator selected by `est`.

For MLE, the latent accuracy and speed components are estimated by
likelihood maximization. For MAP, the joint posterior mode of the two
latent components is obtained by a Newton-Raphson procedure. For EAP,
numerical integration over a two-dimensional quadrature grid is used.

When `external` is supplied, the latent person scores are still based on
the observed response data, but model-based count, time, and WCPM
outcomes are calculated using the specified calibrated tasks rather than
the tasks observed for that person.

Scoring is performed in parallel across person-by-occasion cases.

## References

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

[`scoring`](https://kamataak.github.io/bspam/reference/scoring.md) for
the main scoring interface,
[`fit.model`](https://kamataak.github.io/bspam/reference/fit.model.md)
for model calibration, and
[`get.cases`](https://kamataak.github.io/bspam/reference/get.cases.md)
for constructing person-by-occasion identifiers.

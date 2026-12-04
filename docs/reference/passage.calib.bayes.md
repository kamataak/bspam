# Task calibration example output object by Bayes

This is an example calibration output object obtained using the Bayesian
estimator in `fit.model`, with `est = "bayes"`. The object contains
calibrated oral reading fluency passage parameters together with
population-level hyperparameters.

## Usage

``` r
passage.calib.bayes
```

## Format

A list of two elements: `$pass.param` is a data frame with 150 rows and
10 variables, and `$hyper.param` is a data frame with 1 row and 4
variables.

`$pass.param`

- `a`:

  parameter controlling binomial success probabilities

- `b`:

  parameter controlling binomial success probabilities

- `alpha`:

  parameter controlling reading times

- `beta`:

  parameter controlling reading times

- `se_a`:

  standard error of a

- `se_b`:

  standard error of b

- `se_alpha`:

  standard error of alpha

- `se_beta`:

  standard error of beta

- `passage.id`:

  passage ID

- `nwords.p`:

  total number of words in the passage

`$hyper.param`

- `vartau`:

  variance of latent speed ability tau

- `rho`:

  correlation between the two latent variables

- `se_vartau`:

  standard error of vartau

- `se_rho`:

  standard error of rho

## Source

<https://jnese.github.io/core-blog/>

## References

Nese, J. F. T. & Kamata, A. (2014-2018). Measuring Oral Reading Fluency:
Computerized Oral Reading Evaluation (Project No. R305A140203)
\[Grant\]. Institute of Education Sciences, U.S. Department of
Education.

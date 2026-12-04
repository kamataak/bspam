# Summarize bootstrap scoring results

Prints and returns bootstrap-based scoring results from an object of
class `"bootstrap"`. The method can alternatively report cases for which
the bootstrap procedure produced an error.

## Usage

``` r
# S3 method for class 'bootstrap'
summary(
  object,
  digits = 4,
  geterror = FALSE,
  verbose = TRUE,
  factor.scores = FALSE,
  ...
)
```

## Arguments

- object:

  A bootstrap scoring object of class `"bootstrap"`.

- digits:

  Integer retained for compatibility with the summary method. The
  current screen output is formatted to three decimal places. Default is
  `4`.

- geterror:

  Logical. If `TRUE`, the method reports `object$error_case` instead of
  the bootstrap scoring table. Default is `FALSE`.

- verbose:

  Logical. If `TRUE`, the formatted bootstrap summary is printed.
  Processed results are returned invisibly. Default is `TRUE`.

- factor.scores:

  Logical. If `FALSE`, columns whose names contain `"theta"` or `"tau"`
  are removed. Default is `FALSE`.

- ...:

  Additional arguments for the summary method. Currently not used.

## Value

With nonempty bootstrap output, invisibly returns the processed
bootstrap scoring table. With `geterror = TRUE` and available error
cases, invisibly returns `object$error_case`. Otherwise an informative
message is printed.

## Details

With `geterror = FALSE`, the method summarizes `object$bootstrap.out`.
Numeric scoring columns are formatted to three decimal places for screen
display, while returned values remain numeric.

With `geterror = TRUE`, existing error cases are printed and returned
invisibly. If no error cases are present, the method prints a message.
If the bootstrap output contains no columns, it prints
`"Bootstrap has 0 obs."`.

## See also

[`scoring`](https://kamataak.github.io/bspam/reference/scoring.md) and
[`summary.scoring`](https://kamataak.github.io/bspam/reference/summary.scoring.md).

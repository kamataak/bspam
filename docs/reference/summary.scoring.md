# Summarize bspam scoring results

Prints and returns a person-level summary from an object of class
`"scoring"`. The method supports both task-level and testlet scoring
output.

## Usage

``` r
# S3 method for class 'scoring'
summary(
  object,
  digits = 4,
  verbose = TRUE,
  factor.scores = TRUE,
  show = "short",
  ...
)
```

## Arguments

- object:

  A scoring object of class `"scoring"`, typically returned by
  [`scoring`](https://kamataak.github.io/bspam/reference/scoring.md).

- digits:

  Integer retained for compatibility with the summary method. The
  current screen output is formatted to three decimal places. Default is
  `4`.

- verbose:

  Logical. If `TRUE`, the formatted summary is printed. The processed
  summary data are returned invisibly regardless of this setting.
  Default is `TRUE`.

- factor.scores:

  Logical. If `FALSE`, columns whose names contain `"theta"` or `"tau"`
  are removed. Default is `TRUE`.

- show:

  Character string controlling the amount of information. With `"short"`
  (default), observed-data and design-summary columns are omitted. With
  `"long"`, those columns are retained.

- ...:

  Additional arguments for the summary method. Currently not used.

## Value

Invisibly returns a data frame containing the processed person-level
scoring summary. Included columns depend on `factor.scores`, `show`,
scoring type, and whether ORF/WCPM output is present.

## Details

The method automatically distinguishes task-level scoring output from
testlet scoring output. For task-level results, the short display
removes occasion, group, task count, maximum-count total, observed-count
total, observed time, and observed WCPM when present. For testlet
results, the corresponding sub-task and testlet-specific fields are
handled as well.

When `verbose = TRUE`, a formatted table is printed. The invisibly
returned object contains the corresponding numeric summary data rather
than the display-formatted values.

## See also

[`scoring`](https://kamataak.github.io/bspam/reference/scoring.md) and
[`summary.bootstrap`](https://kamataak.github.io/bspam/reference/summary.bootstrap.md).

# Prepare response data for bspam analyses

Prepares long-format response data for model fitting and scoring with
bspam. The function standardizes the required variable names and
constructs the data structures used internally by the package.

## Usage

``` r
prep(
  data = data,
  person.id = "",
  task.id = "",
  sub.task.id = "",
  occasion = "",
  group = "",
  max.counts = "",
  obs.counts = "",
  time = "",
  cens = "",
  sentence_level = FALSE
)
```

## Arguments

- data:

  A data frame containing the response data in long format.

- person.id:

  Quoted variable name in `data` identifying persons.

- task.id:

  Quoted variable name in `data` identifying tasks. In the ORF
  assessment context, this is the passage identifier.

- sub.task.id:

  Quoted variable name in `data` identifying sub-tasks. In the ORF
  assessment context, this is the sentence identifier. This argument is
  required when `sentence_level = TRUE`.

- occasion:

  Quoted variable name in `data` identifying measurement occasions. If
  omitted, all observations are assigned to a single occasion.

- group:

  Quoted variable name in `data` identifying groups. If omitted, all
  observations are assigned to a single group.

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

  Optional quoted variable name in `data` containing censoring
  indicators. For sentence-level data, if this argument is omitted, all
  observations are treated as fully observed and a censoring indicator
  equal to `0` is created internally.

- sentence_level:

  Logical. If `FALSE`, task-level data are prepared. If `TRUE`,
  sub-task-level data are prepared. Default is `FALSE`.

## Value

A prepared-data object containing two components:

- `data.long`:

  A standardized long-format data frame using the variable names
  expected internally by bspam.

- `data.wide`:

  A list of matrices and vectors used by the model-fitting and scoring
  functions.

For task-level data, the returned object has class `"prepared.task"`.
Its `data.wide` component contains `Y`, the observed count matrix;
`logT10`, the matrix of log-transformed completion times standardized to
10 units; `N`, the vector of task maximum counts; and `I`, the number of
tasks.

For sub-task-level data, the returned object has class
`"prepared.sub.task"`. Its `data.wide` component contains the
corresponding count, time, and maximum-count structures used for
sentence-level analyses.

## Details

Both task-level and sub-task-level data are supported. In oral reading
fluency (ORF) applications, task-level data correspond to passage-level
observations, whereas sub-task-level data correspond to sentence-level
observations nested within passages.

For task-level data, `prep()` reshapes the observed count and time
variables into person-by-task structures used by the task-level
speed-accuracy model. Reading or completion times are transformed to the
natural logarithm of time standardized to 10 task units. In ORF
applications, this corresponds to log reading time per 10 words.

For sub-task-level data, the function preserves the task and sub-task
structure in the standardized long-format data and constructs
corresponding person-by-observation matrices for sentence-level
analyses.

If `occasion` or `group` is not supplied, a constant value of `1` is
created for that variable. For sentence-level data, if `cens` is not
supplied, a censoring variable containing zeros is created, indicating
that all observations are treated as fully observed.

## See also

[`fit.model`](https://kamataak.github.io/bspam/reference/fit.model.md)
for model calibration and
[`scoring`](https://kamataak.github.io/bspam/reference/scoring.md) for
person-level scoring.

## Examples

``` r
prepared <- prep(
  data = passage2,
  person.id = "id.student",
  task.id = "id.passage",
  occasion = "occasion",
  group = "grade",
  max.counts = "numwords.pass",
  obs.counts = "wrc",
  time = "sec"
)
```

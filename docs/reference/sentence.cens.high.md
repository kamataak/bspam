# Sentence-level data set with high censoring

This is an example data set. It is a sentence-level Oral Reading Fluency
assessment data set with high proportion of censoring data for 58
students who were assigned to read 4 passages with a total of 23
sentences. The data is a small subset of the data collected by Nese and
Kamata (2014-2018).

## Usage

``` r
sentence.cens.high
```

## Format

1334 rows and 9 variables:

- `id.student`:

  unique student identifier

- `grade`:

  student grade level

- `id.passage`:

  unique passage identifier

- `ind.passage`:

  passage index

- `id.sentence`:

  unique sentence sequence

- `numwords.sent`:

  the total number of words in the sentence

- `wrc`:

  the number of words read correct

- `sec`:

  time to read the sentence in seconds

- `cens`:

  censoring indicator, where 1 indicates a censored observation and 0
  indicates a fully observed observation

## Source

<https://jnese.github.io/core-blog/>

## References

Nese, J. F. T. & Kamata, A. (2014-2018). Measuring Oral Reading Fluency:
Computerized Oral Reading Evaluation (Project No. R305A140203)
\[Grant\]. Institute of Education Sciences, U.S. Department of
Education.

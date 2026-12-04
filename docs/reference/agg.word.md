# Aggregate word-level ORF data

Aggregates word-level response and timing data to the sentence or
passage level. The function calculates words read correctly, elapsed
reading time, the number of words, and observed words-correct-per-minute
(WCPM).

## Usage

``` r
agg.word(
  data,
  agg.level = "sentence",
  person.id = "",
  passage.id = "",
  word.pos.sen = "",
  word.pos.pas = "",
  sen.pos.pas = "",
  start.time = "",
  end.time = "",
  time.scale = "centi",
  score = ""
)
```

## Arguments

- data:

  A data frame containing word-level response and timing data.

- agg.level:

  Character string specifying the aggregation level. Available options
  are `"sentence"` and `"passage"`. Default is `"sentence"`.

- person.id:

  Quoted variable name identifying persons.

- passage.id:

  Quoted variable name identifying passages.

- word.pos.sen:

  Quoted variable name giving each word's position within a sentence.
  Required when `agg.level = "sentence"`.

- word.pos.pas:

  Quoted variable name giving each word's position within a passage.
  Required when `agg.level = "passage"`.

- sen.pos.pas:

  Quoted variable name giving each sentence's position within a passage.
  Required when `agg.level = "sentence"`.

- start.time:

  Quoted variable name giving the word-level start time.

- end.time:

  Quoted variable name giving the word-level end time.

- time.scale:

  Character string indicating the unit of the input start and end times.
  Use `"centi"` for hundredths of a second or `"sec"` for seconds.
  Default is `"centi"`.

- score:

  Quoted variable name giving the word-level accuracy indicator, coded
  `1` for a correctly read word and `0` otherwise.

## Value

A data frame containing the aggregated response information.
Sentence-level output includes `wrc`, `secs`, `nwords.sen`, and
`wcpm.sen`. Passage-level output includes `wrc`, `secs`, `nwords.pas`,
and `wcpm.pas`.

## Details

When `agg.level = "sentence"`, the output contains one row per
person-by-passage-by-sentence combination. When `agg.level = "passage"`,
the output contains one row per person-by-passage combination.

Regardless of the input `time.scale`, the returned elapsed-time variable
is expressed in seconds. Observed WCPM is calculated as the number of
words read correctly divided by elapsed time in seconds, multiplied by
60.

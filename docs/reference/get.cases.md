# Create person-by-occasion case identifiers

Creates unique case identifiers by combining the `person.id` and
`occasion` variables in prepared response data. These identifiers are
used by scoring functions to identify person-by-occasion records.

## Usage

``` r
get.cases(data)
```

## Arguments

- data:

  A data frame containing `person.id` and `occasion` variables.

## Value

Invisibly returns a one-column data frame containing unique case
identifiers in the variable `cases`.

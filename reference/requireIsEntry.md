# Restrict cohort to specific entry

`requireIsEntry()` filters cohort records, keeping only a range of
specified cohort entries per person and cohort, ordered by
`cohort_start_date`.

## Usage

``` r
requireIsEntry(
  cohort,
  entryRange,
  cohortId = NULL,
  reason = "Restricted to entries between {minEntry} and {maxEntry}",
  name = tableName(cohort)
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- entryRange:

  Integerish numeric vector of length 1 or 2 specifying the entry
  numbers to include (values must be \>= 0). A single value keeps only
  that exact entry; two values define the inclusive minimum and maximum
  entries, with `Inf` supported as the upper bound.

- cohortId:

  Vector identifying which cohorts to modify (cohort_definition_id or
  cohort_name). If NULL, all cohorts will be used; otherwise, only the
  specified cohorts will be modified, and the rest will remain
  unchanged.

- reason:

  Character string or glue expression used in the attrition table. Glue
  expressions can contain `{minEntry}` and `{maxEntry}`.

- name:

  Name of the new cohort table created in the cdm object.

## Value

A cohort table in a cdm reference.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpdlkGAt/id_mds' already exists
#> ℹ Reading GiBleed tables.
cdm$cohort1 <- requireIsEntry(cdm$cohort1, c(1, Inf))
#> Warning: The `name` argument was not provided.
#> ℹ The original "cohort1" table will be overwritten.
#> ℹ To avoid this, set `name = '<new_table_name>'` in your function call.
# }
```

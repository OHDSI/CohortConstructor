# Require that an index date is within a date range

`requireInDateRange()` filters cohort records, keeping only those for
which the index date is within the specified date range.

## Usage

``` r
requireInDateRange(
  cohort,
  dateRange,
  cohortId = NULL,
  indexDate = "cohort_start_date",
  atFirst = FALSE,
  reason = "{indexDate} {temporality} {date}{atFirst}",
  name = tableName(cohort)
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- dateRange:

  A date vector of length two with the minimum and maximum dates between
  which the index date must have been observed. Use `NA` to leave either
  bound open.

- cohortId:

  Vector identifying which cohorts to modify (cohort_definition_id or
  cohort_name). If NULL, all cohorts will be used; otherwise, only the
  specified cohorts will be modified, and the rest will remain
  unchanged.

- indexDate:

  Name of the column in the cohort that contains the date of interest.

- atFirst:

  A logical value of length 1. If `FALSE` (the default), the requirement
  is applied to all records; if `TRUE`, it is only required for the
  first entry of each subject.

- reason:

  Character vector with one reason per supplied date bound, in
  lower-then-upper order, or a glue expression producing that many
  reasons. Unbounded dates do not require a reason. Glue expressions can
  contain: `{indexDate}`, `{temporality}`, `{date}`, `{atFirst}`.

- name:

  Name of the new cohort table created in the cdm object.

## Value

The cohort table with any cohort entries outside of the date range
dropped

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpW0yUUh/id_boq' already exists
#> ℹ Reading GiBleed tables.

cdm$cohort2 <- cdm$cohort1 |>
  requireInDateRange(
    indexDate = "cohort_start_date",
    dateRange = as.Date(c("2010-01-01", "2019-01-01")),
    name = "cohort2"
  )

# modify same input cohort table to start between 2010 until end of data
cdm$cohort1 <- cdm$cohort1 |>
  requireInDateRange(
    indexDate = "cohort_start_date",
    dateRange = as.Date(c("2010-01-01", NA))
  )
#> Warning: The `name` argument was not provided.
#> ℹ The original "cohort1" table will be overwritten.
#> ℹ To avoid this, set `name = '<new_table_name>'` in your function call.
# }
```

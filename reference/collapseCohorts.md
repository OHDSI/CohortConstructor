# Collapse cohort entries using a certain gap to concatenate records

`collapseCohorts()` concatenates cohort records, allowing for some
number of days between one finishing and the next starting. Records are
only collapsed within the same `cohort_definition_id`, `subject_id`, and
`observation_period_id`.

## Usage

``` r
collapseCohorts(
  cohort,
  cohortId = NULL,
  gap = 0,
  reason = "Collapse cohort with a gap of {gap} days.",
  name = tableName(cohort),
  .softValidation = FALSE
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- cohortId:

  Vector identifying which cohorts to modify (cohort_definition_id or
  cohort_name). If NULL, all cohorts will be used; otherwise, only the
  specified cohorts will be modified, and the rest will remain
  unchanged.

- gap:

  Number of days between two subsequent cohort entries to be merged in a
  single cohort record. Must be a single non-negative integerish numeric
  value (defaults to `0`). In `collapseCohorts` and `unionCohorts`,
  `Inf` merges all entries within the same observation period.

- reason:

  Character string of length 1 or glue expression that is used to append
  one line in the attrition table. Glue statement can contain: `{gap}`.
  After gluing it must produce a length 1 character.

- name:

  Name of the new cohort table created in the cdm object.

- .softValidation:

  Whether to perform a soft validation of consistency. If set to FALSE
  four additional checks will be performed: 1) a check that cohort end
  date is not before cohort start date, 2) a check that there are no
  missing values in required columns, 3) a check that cohort duration is
  all within observation period, and 4) that there are no overlapping
  cohort entries

## Value

A `cohort_table` object stored in the `cdm` under `name`, with cohort
records collapsed for the specified `cohortId` and attrition updated.
Extra columns from the input `cohort` are dropped, and cohorts not in
`cohortId` are kept unchanged. If no valid `cohortId` is supplied, a
warning is issued and the entry cohort is returned unchanged.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmptwuGCX/id_mds' already exists
#> ℹ Reading GiBleed tables.
# collapse just cohort 1, with a gap of 7 days
cdm$cohort1 <- cdm$cohort1 |>
  collapseCohorts(cohortId = 1, gap = 7)
#> Warning: The `name` argument was not provided.
#> ℹ The original "cohort1" table will be overwritten.
#> ℹ To avoid this, set `name = '<new_table_name>'` in your function call.

# collapse both cohorts with a gap of 1 year, and change table name
cdm$collapsed_cohort <- cdm$cohort1 |>
  collapseCohorts(gap = 365, name = "collapsed_cohort")
# }
```

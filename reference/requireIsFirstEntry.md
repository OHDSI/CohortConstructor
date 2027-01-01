# Restrict cohort to first entry

`requireIsFirstEntry()` filters cohort records, keeping only the first
cohort entry (earliest `cohort_start_date`) per person within each
cohort. When `cohortId` is specified, only those cohorts are modified
while all other cohorts are kept unchanged. Attrition is recorded for
the modified cohorts, and if `cohortId` is invalid (empty after
validation), the entry cohort is returned unmodified with a warning.

## Usage

``` r
requireIsFirstEntry(
  cohort,
  cohortId = NULL,
  reason = "Restricted to first entry",
  name = tableName(cohort),
  .softValidation = TRUE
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

- reason:

  A single character string to populate the reason in the attrition.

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

A cohort table in a cdm reference.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpfHpCbv/id_mds' already exists
#> ℹ Reading GiBleed tables.
cdm$cohort1 <- requireIsFirstEntry(cdm$cohort1)
#> Warning: The `name` argument was not provided.
#> ℹ The original "cohort1" table will be overwritten.
#> ℹ To avoid this, set `name = '<new_table_name>'` in your function call.
# }
```

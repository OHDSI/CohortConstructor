# Copy a cohort table

`copyCohorts()` copies an existing cohort table to a new location. It
can optionally restrict the operation to specific cohorts via
`cohortId`, and when `n` is greater than 1 it replicates each cohort `n`
times within the new table with suffixed cohort names and new
`cohort_definition_id` values.

## Usage

``` r
copyCohorts(cohort, name, n = 1, cohortId = NULL, .softValidation = TRUE)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- name:

  Name of the new cohort table created in the cdm object.

- n:

  A single finite integer greater than or equal to `1` specifying the
  number of copies of each selected cohort in the new table.

- cohortId:

  Vector identifying which cohorts to include (`cohort_definition_id` or
  `cohort_name`). If `NULL`, all cohorts are included. Cohorts not
  included are removed from the cohort set, unless retained via
  arguments such as `keepOriginalCohorts = TRUE`.

- .softValidation:

  Whether to perform a soft validation of consistency. If set to FALSE
  four additional checks will be performed: 1) a check that cohort end
  date is not before cohort start date, 2) a check that there are no
  missing values in required columns, 3) a check that cohort duration is
  all within observation period, and 4) that there are no overlapping
  cohort entries

## Value

A new cohort table containing cohorts from the original cohort table.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpfHpCbv/id_mds' already exists
#> ℹ Reading GiBleed tables.
cdm$cohort3 <- copyCohorts(cdm$cohort1, n = 2, cohortId = 1, name = "cohort3")
# }
```

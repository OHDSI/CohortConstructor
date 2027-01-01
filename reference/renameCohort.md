# Utility function to change the name of a cohort

`renameCohort()` updates the `cohort_name` attribute in a cohort table's
settings for the specified cohorts. When `newCohortName` is a single
string containing `{cohort_name}`, it replaces that placeholder with
each existing cohort name across the table. The resulting
`newCohortName` values must be unique, non-empty character strings
matching the length of `cohortId`.

## Usage

``` r
renameCohort(cohort, newCohortName, cohortId = NULL, .softValidation = TRUE)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- newCohortName:

  A character vector of unique, non-empty new cohort names with the same
  length as `cohortId`, or a single string containing `{cohort_name}` to
  replace.

- cohortId:

  Vector identifying which cohorts to modify (cohort_definition_id or
  cohort_name). If NULL, all cohorts will be used; otherwise, only the
  specified cohorts will be modified, and the rest will remain
  unchanged.

- .softValidation:

  Whether to perform a soft validation of consistency. If set to FALSE
  four additional checks will be performed: 1) a check that cohort end
  date is not before cohort start date, 2) a check that there are no
  missing values in required columns, 3) a check that cohort duration is
  all within observation period, and 4) that there are no overlapping
  cohort entries

## Value

A cohort_table object.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpfHpCbv/id_mds' already exists
#> ℹ Reading GiBleed tables.

settings(cdm$cohort1)
#> # A tibble: 1 × 2
#>   cohort_definition_id cohort_name
#>                  <int> <chr>      
#> 1                    1 cohort_1   

cdm$cohort1 <- cdm$cohort1 |>
  renameCohort(newCohortName = "new_name")

settings(cdm$cohort1)
#> # A tibble: 1 × 2
#>   cohort_definition_id cohort_name
#>                  <int> <chr>      
#> 1                    1 new_name   
# }
```

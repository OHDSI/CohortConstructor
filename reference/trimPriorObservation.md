# Trim cohort on prior observation

`trimPriorObservation()` resets the cohort start date and filters
records so that the specified minimum prior observation criteria are
satisfied.

## Usage

``` r
trimPriorObservation(
  cohort,
  minPriorObservation,
  cohortId = NULL,
  reason = "Prior observation requirement: {minPriorObservation} days",
  name = tableName(cohort),
  .softValidation = FALSE
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- minPriorObservation:

  A minimum number of continuous prior observation days in the database.

- cohortId:

  Vector identifying which cohorts to modify (cohort_definition_id or
  cohort_name). If NULL, all cohorts will be used; otherwise, only the
  specified cohorts will be modified, and the rest will remain
  unchanged.

- reason:

  Character string of length 1 or glue expression that is used to append
  one line in the attrition table. Glue statement can contain:
  `{minPriorObservation}`, `{atFirst}`. After gluing it must produce a
  length 1 character.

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

A `cohort_table` with trimmed `cohort_start_date` containing only
records satisfying the prior observation requirement, along with updated
cohort settings and attrition. If `cohortId` is invalid or empty, a
warning is issued and an empty `cohort_table` is returned.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpfHpCbv/id_boq' already exists
#> ℹ Reading GiBleed tables.

cdm$cohort1 |>
  trimPriorObservation(minPriorObservation = 365)
#> Warning: The `name` argument was not provided.
#> ℹ The original "cohort1" table will be overwritten.
#> ℹ To avoid this, set `name = '<new_table_name>'` in your function call.
#> ℹ Building new trimmed cohort
#> Adding demographics information
#> Creating initial cohort
#> Trim prior observation
#> ✔ Cohort trimmed
#> # A tibble: 44 × 4
#>    cohort_definition_id subject_id cohort_start_date cohort_end_date
#>                   <int>      <int> <date>            <date>         
#>  1                    1          1 2005-05-25        2006-08-20     
#>  2                    1          2 1987-06-29        1990-01-03     
#>  3                    1          6 2015-01-05        2015-02-21     
#>  4                    1         10 2008-12-27        2010-04-02     
#>  5                    1         13 2011-01-02        2011-06-29     
#>  6                    1         14 1995-02-12        2002-11-12     
#>  7                    1         17 2008-06-28        2008-12-28     
#>  8                    1         20 2013-05-08        2014-01-08     
#>  9                    1         21 2018-10-05        2018-12-14     
#> 10                    1         22 1997-08-22        1999-06-21     
#> # ℹ 34 more rows
# }
```

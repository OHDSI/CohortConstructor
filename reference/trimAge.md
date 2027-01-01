# Trim cohort on age

`trimAge()` resets the cohort start and end dates and filters records so
that the specified age range criteria are satisfied.

## Usage

``` r
trimAge(
  cohort,
  ageRange,
  ageUnit = "years",
  cohortId = NULL,
  reason = "Age requirement: {minAge} to {maxAge} {ageUnit}",
  name = tableName(cohort),
  .softValidation = FALSE
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- ageRange:

  A list of vectors specifying minimum and maximum age.

- ageUnit:

  Unit for `ageRange`: either `"years"` (default) or `"days"`. Only a
  single unit is allowed.

- cohortId:

  Vector identifying which cohorts to modify (cohort_definition_id or
  cohort_name). If NULL, all cohorts will be used; otherwise, only the
  specified cohorts will be modified, and the rest will remain
  unchanged.

- reason:

  Character string of length 1 or glue expression that is used to append
  one line in the attrition table. Glue statement can contain:
  `{ageRange}`, `{atFirst}`. After gluing it must produce a length 1
  character.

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

A `cohort_table` with trimmed `cohort_start_date` and `cohort_end_date`
containing only records satisfying the age requirement, along with
updated cohort settings and attrition. If `cohortId` is invalid or
empty, a warning is issued and an empty `cohort_table` is returned.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpfHpCbv/id_mds' already exists
#> ℹ Reading GiBleed tables.

cdm$cohort1 |>
  trimAge(ageRange = list(c(18, 65)))
#> Warning: The `name` argument was not provided.
#> ℹ The original "cohort1" table will be overwritten.
#> ℹ To avoid this, set `name = '<new_table_name>'` in your function call.
#> ℹ Building new trimmed cohort
#> Adding demographics information
#> Creating initial cohort
#> Trim age
#> ✔ Cohort trimmed
#> # A tibble: 43 × 4
#>    cohort_definition_id subject_id cohort_start_date cohort_end_date
#>                   <int>      <int> <date>            <date>         
#>  1                    1          2 1987-06-29        1990-01-03     
#>  2                    1          6 2014-03-30        2015-02-21     
#>  3                    1          7 2018-04-07        2018-04-25     
#>  4                    1         13 2010-12-10        2011-06-29     
#>  5                    1         14 1995-03-20        2002-11-12     
#>  6                    1         15 2009-04-01        2009-11-09     
#>  7                    1         17 2008-06-28        2008-12-28     
#>  8                    1         18 2019-08-14        2019-08-15     
#>  9                    1         20 2013-05-08        2014-01-08     
#> 10                    1         21 2018-10-05        2018-12-14     
#> # ℹ 33 more rows
# }
```

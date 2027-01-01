# Trim cohort dates to be within a certain interval of days

`trimDuration()` resets the cohort start and end dates relative to the
original cohort start date, trimming entries to the specified range of
days and dropping records whose trimmed start date falls after their end
date. It also records the change in cohort attrition.

## Usage

``` r
trimDuration(
  cohort,
  daysInCohort,
  cohortId = NULL,
  reason = "Trim records to {daysInCohort[1]} to {daysInCohort[2]} days following entry",
  name = tableName(cohort),
  .softValidation = FALSE
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- daysInCohort:

  Length-2 integer or numeric vector giving the minimum and maximum
  number of days in the cohort relative to the current cohort start
  date. Cohort entries are trimmed to these bounds (use `Inf` for the
  upper bound to avoid trimming the end date). Note that cohort entry
  and exit on the same day counts as one day in the cohort. Set the
  lower bound to 1 to keep the cohort start date unchanged.

- cohortId:

  Vector identifying which cohorts to modify (cohort_definition_id or
  cohort_name). If NULL, all cohorts will be used; otherwise, only the
  specified cohorts will be modified, and the rest will remain
  unchanged.

- reason:

  Character string of length 1 or glue expression that is used to append
  one line in the attrition table. Glue statement can contain:
  `{daysInCohort}`. After gluing it must produce a length 1 character.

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

A `cohort_table` object with cohort dates trimmed to the specified day
range and any entries with `cohort_start_date > cohort_end_date`
dropped. Cohort attrition is updated.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpfHpCbv/id_boq' already exists
#> ℹ Reading GiBleed tables.

cdm$cohort1 |>
  requireDuration(daysInCohort = c(2, Inf))
#> Warning: The `name` argument was not provided.
#> ℹ The original "cohort1" table will be overwritten.
#> ℹ To avoid this, set `name = '<new_table_name>'` in your function call.
#> # A tibble: 54 × 4
#>    cohort_definition_id subject_id cohort_start_date cohort_end_date
#>  *                <int>      <int> <date>            <date>         
#>  1                    1          1 2005-05-25        2006-08-20     
#>  2                    1          2 1987-06-29        1990-01-03     
#>  3                    1          6 2014-03-30        2015-02-21     
#>  4                    1          7 2018-04-07        2018-04-25     
#>  5                    1         10 2008-12-27        2010-04-02     
#>  6                    1         13 2010-12-10        2011-06-29     
#>  7                    1         14 1995-02-12        2002-11-12     
#>  8                    1         15 2009-04-01        2009-11-09     
#>  9                    1         17 2008-06-28        2008-12-28     
#> 10                    1         18 2019-08-14        2019-08-15     
#> # ℹ 44 more rows
# }
```

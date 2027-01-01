# Require cohort subjects are present (or absent) in another cohort

`requireCohortIntersect()` filters a cohort table based on a requirement
that an individual is seen (or not seen) in another cohort in some time
window around an index date.

## Usage

``` r
requireCohortIntersect(
  cohort,
  targetCohortTable,
  window,
  intersections = c(1, Inf),
  cohortId = NULL,
  targetCohortId = NULL,
  combinationCriteria = "all",
  indexDate = "cohort_start_date",
  targetStartDate = "cohort_start_date",
  targetEndDate = "cohort_end_date",
  censorDate = NULL,
  atFirst = FALSE,
  name = tableName(cohort),
  .softValidation = TRUE
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- targetCohortTable:

  Name of the cohort table that we want to check for intersect.

- window:

  A numeric vector of length two (or a list containing a single
  length-two numeric vector) specifying the minimum and maximum days
  from `indexDate` over which to consider events. Only one time window
  is supported.

- intersections:

  A range indicating number of intersections for criteria to be
  fulfilled. If a single number is passed, the number of intersections
  must match this.

- cohortId:

  Vector identifying which cohorts to modify (cohort_definition_id or
  cohort_name). If NULL, all cohorts will be used; otherwise, only the
  specified cohorts will be modified, and the rest will remain
  unchanged.

- targetCohortId:

  Vector of cohort definition IDs to include. If `NULL`, all cohorts in
  `targetCohortTable` are included.

- combinationCriteria:

  Can be 'all', 'any', or a numeric vector that specifies how many of
  the targets must meet the intersection requirement. Examples: 'all':
  must meet criteria for each. 'any': must meet criteria for at least
  one. Single value: e.g., `4`, exactly 4 cohorts must meet the
  criteria. If there were 4 target cohorts, this would be the same as
  'all'. Range: e.g., `c(2, Inf)`, must meet criteria for at least 2 of
  the target cohorts. Note, `c(1, Inf)` is equivalent to 'any'.

- indexDate:

  Name of the column in the cohort that contains the date to compute the
  intersection.

- targetStartDate:

  Start date of reference in the target table.

- targetEndDate:

  End date of reference in the target table. If `NULL`, incidence of
  target event in the window will be considered as intersection,
  otherwise prevalence of that event will be used as intersection
  (overlap between cohort and event).

- censorDate:

  Whether to censor overlap events at a specific date or a column date
  of the cohort.

- atFirst:

  A logical value of length 1. If `FALSE` (the default), the requirement
  is applied to all records; if `TRUE`, it is only required for the
  first entry of each subject.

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

A `cohort_table` object with only those entries satisfying the criteria
for the specified `cohortId` (cohorts not in `cohortId` are kept
unchanged), with attrition recorded. If `cohortId` is invalid (length
0), the entry `cohort` is returned unchanged with a warning.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> ℹ Reading GiBleed tables.
cdm$cohort1 |>
  requireCohortIntersect(targetCohortTable = "cohort2",
                         targetCohortId = 1,
                         indexDate = "cohort_start_date",
                         window = c(-Inf, 0))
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

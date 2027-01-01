# Require cohort subjects are present in another clinical table

`requireTableIntersect()` filters a cohort table based on a requirement
that an individual is seen (or not seen) to have a record (or no
records) in a clinical table in some time window around an index date.

## Usage

``` r
requireTableIntersect(
  cohort,
  tableName,
  window,
  intersections = c(1, Inf),
  cohortId = NULL,
  indexDate = "cohort_start_date",
  targetStartDate = startDateColumn(tableName),
  targetEndDate = endDateColumn(tableName),
  inObservation = TRUE,
  censorDate = NULL,
  atFirst = FALSE,
  name = tableName(cohort),
  .softValidation = TRUE
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- tableName:

  Name of the table to check for intersect.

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

- inObservation:

  If TRUE only records inside an observation period will be considered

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

A `cohort_table` object written to the CDM under `name`, with cohort
attrition updated for the cohorts specified in `cohortId` (other cohorts
remain unchanged). If `cohortId` has length 0, a warning is issued and
the entry cohort is returned unchanged.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpfHpCbv/id_boq' already exists
#> ℹ Reading GiBleed tables.

cdm$cohort1 |>
  requireTableIntersect(tableName = "drug_exposure",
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

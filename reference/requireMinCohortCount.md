# Filter cohorts to keep only records for those with a minimum amount of subjects

`requireMinCohortCount()` filters an existing cohort table, keeping only
records from cohorts with a minimum number of individuals. Only cohorts
specified in `cohortId` are evaluated against `minCohortCount` using
[`cohortCount()`](https://darwin-eu.github.io/omopgenerics/reference/cohortCount.html);
cohorts with fewer `number_subjects` are dropped, and `updateSettings`
controls whether attrition is recorded or dropped cohorts are removed
from the cohort table attributes.

## Usage

``` r
requireMinCohortCount(
  cohort,
  minCohortCount,
  cohortId = NULL,
  updateSettings = FALSE,
  reason = "Fewer than minimum cohort count of {minCohortCount}",
  name = tableName(cohort),
  .softValidation = TRUE
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- minCohortCount:

  The minimum count of subjects (a single integer) for a cohort to be
  included. Cohorts in `cohortId` with fewer `number_subjects` are
  dropped.

- cohortId:

  Vector identifying which cohorts to modify (cohort_definition_id or
  cohort_name). If NULL, all cohorts will be used; otherwise, only the
  specified cohorts will be modified, and the rest will remain
  unchanged.

- updateSettings:

  A logical value indicating how dropped cohorts are handled in the
  cohort table attributes (default `FALSE`). If `TRUE`, dropped cohorts
  are removed from settings, attrition, counts, and codelist. If
  `FALSE`, these attributes are retained and attrition is recorded with
  `reason` for the evaluated cohorts.

- reason:

  Character string of length 1 or glue expression that is used to append
  one line in the attrition table. Glue statement can contain:
  `{minCohortCount}`. After gluing it must produce a length 1 character.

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

A `cohort_table` object in the CDM reference (stored under `name`)
containing the retained cohort records, with attributes updated
according to `updateSettings`.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpfHpCbv/id_mds' already exists
#> ℹ Reading GiBleed tables.

cdm$cohort1 |>
  requireMinCohortCount(5)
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

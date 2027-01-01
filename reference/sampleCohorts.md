# Sample a cohort table for a given number of individuals

`sampleCohorts()` samples an existing cohort table for a given number of
people. All records of these individuals are preserved.

## Usage

``` r
sampleCohorts(
  cohort,
  n,
  independent = TRUE,
  cohortId = NULL,
  name = tableName(cohort),
  .softValidation = TRUE
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- n:

  A single integer specifying the number of people to be sampled.

- independent:

  A logical value of length 1 (default `TRUE`). If `TRUE`, cohorts are
  sampled independently with each cohort randomly sampled for `n`
  individuals. If `FALSE`, cohorts are jointly sampled for `n`
  individuals across the selected cohorts.

- cohortId:

  Vector identifying which cohorts to modify (cohort_definition_id or
  cohort_name). If NULL, all cohorts will be used; otherwise, only the
  specified cohorts will be modified, and the rest will remain
  unchanged.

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

A `cohort_table` object with the specified cohorts sampled and cohort
attrition recorded, or the entry cohort unchanged if `cohortId` is
invalid or all specified cohorts have `n` or fewer individuals.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpfHpCbv/id_boq' already exists
#> ℹ Reading GiBleed tables.

cdm$cohort2 |> sampleCohorts(cohortId = 1, n = 10)
#> Warning: The `name` argument was not provided.
#> ℹ The original "cohort2" table will be overwritten.
#> ℹ To avoid this, set `name = '<new_table_name>'` in your function call.
#> # A tibble: 120 × 4
#>    cohort_definition_id subject_id cohort_start_date cohort_end_date
#>  *                <int>      <int> <date>            <date>         
#>  1                    1         26 1989-01-15        1991-02-06     
#>  2                    1         48 1997-08-15        2000-10-06     
#>  3                    1         48 2000-10-07        2001-01-31     
#>  4                    1         48 2001-02-01        2005-11-01     
#>  5                    1         48 2010-01-19        2011-10-18     
#>  6                    1         64 1996-12-05        2001-09-26     
#>  7                    1         29 2015-06-07        2015-08-10     
#>  8                    1         29 2015-09-13        2015-10-25     
#>  9                    1         29 2015-11-29        2016-05-15     
#> 10                    1         85 2011-04-02        2012-11-06     
#> # ℹ 110 more rows
# }
```

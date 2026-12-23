# Generate a new cohort table restricting cohort entries to certain years

`yearCohorts()` splits a cohort into multiple cohorts, one for each
year. For each specified year and selected cohort, `cohort_start_date`
and `cohort_end_date` are trimmed to fall between 1 January and 31
December of that year, and records outside the year are excluded. New
cohorts are named by appending `_<year>` to the original cohort name,
with attrition updated and cohort codelists retained. If `cohortId` is
empty, an empty cohort table is returned with a warning; if `years` is
empty, the cohort table is recomputed and returned without splitting.

## Usage

``` r
yearCohorts(
  cohort,
  years,
  cohortId = NULL,
  name = tableName(cohort),
  .softValidation = FALSE
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- years:

  Numeric (integerish) vector of years to restrict cohort entries to. If
  empty, the cohort table is recomputed and returned without splitting.

- cohortId:

  Vector identifying which cohorts to include (`cohort_definition_id` or
  `cohort_name`). If `NULL`, all cohorts are included. Cohorts not
  included are removed from the cohort set, unless retained via
  arguments such as `keepOriginalCohorts = TRUE`, or excluded when
  `negate = TRUE`.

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

A cohort table (`cohort_table` object) containing one cohort for each
combination of selected `cohortId` and `years`, with `year`,
`target_cohort_name`, and `target_cohort_definition_id` added to its
settings. Returns an empty cohort table (with a warning) if `cohortId`
is empty, or the recomputed input cohort table if `years` is empty.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpyE3BsE/id_mds' already exists
#> ℹ Reading GiBleed tables.

cdm$cohort1 <- cdm$cohort1 |>
  yearCohorts(years = 2000:2002)
#> Warning: The `name` argument was not provided.
#> ℹ The original "cohort1" table will be overwritten.
#> ℹ To avoid this, set `name = '<new_table_name>'` in your function call.

settings(cdm$cohort1)
#> # A tibble: 3 × 5
#>   cohort_definition_id cohort_name   target_cohort_definition_id  year
#>                  <int> <chr>                               <int> <int>
#> 1                    1 cohort_1_2000                           1  2000
#> 2                    2 cohort_1_2001                           1  2001
#> 3                    3 cohort_1_2002                           1  2002
#> # ℹ 1 more variable: target_cohort_name <chr>
# }
```

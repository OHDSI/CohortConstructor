# Generate cohort from the union of different cohorts

`unionCohorts()` combines different cohort entries, with those records
that overlap combined and kept. Cohort entries are when an individual
was in *either* of the cohorts. Records within the same observation
period that overlap or are separated by at most `gap` days are merged.
At least two cohorts must be selected.

## Usage

``` r
unionCohorts(
  cohort,
  gap = 0,
  cohortId = NULL,
  cohortName = NULL,
  keepOriginalCohorts = FALSE,
  name = tableName(cohort),
  .softValidation = FALSE
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- gap:

  Number of days between two subsequent cohort entries to be merged in a
  single cohort record. Must be a single non-negative integerish numeric
  value (defaults to `0`). In `collapseCohorts` and `unionCohorts`,
  `Inf` merges all entries within the same observation period.

- cohortId:

  Vector identifying which cohorts to include (`cohort_definition_id` or
  `cohort_name`). If `NULL`, all cohorts are included. Cohorts not
  included are removed from the cohort set, unless retained via
  arguments such as `keepOriginalCohorts = TRUE`.

- cohortName:

  Single character string giving the name of the returned cohort. If
  `NULL`, the cohort name is created by collapsing the individual cohort
  names, separated by `_`. When `keepOriginalCohorts` is `TRUE`, it must
  not match an existing cohort name in `cohort`.

- keepOriginalCohorts:

  A logical of length 1. If `TRUE`, the original cohorts will be
  returned together with the new ones. If `FALSE`, only the new
  cohort(s) will be returned.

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

A `cohort_table` object stored in `cdm` under `name`, containing the
unioned cohort and, when `keepOriginalCohorts` is `TRUE`, the original
cohorts.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpfHpCbv/id_mds' already exists
#> ℹ Reading GiBleed tables.

cdm$cohort2 <- cdm$cohort2 |>
  unionCohorts()
#> Warning: The `name` argument was not provided.
#> ℹ The original "cohort2" table will be overwritten.
#> ℹ To avoid this, set `name = '<new_table_name>'` in your function call.

settings(cdm$cohort2)
#> # A tibble: 1 × 3
#>   cohort_definition_id cohort_name         gap
#>                  <int> <chr>             <dbl>
#> 1                    1 cohort_1_cohort_2     0

# }
```

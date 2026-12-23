# Generate a combination cohort set between the intersection of different cohorts

`intersectCohorts()` combines different cohort entries, with those
records that overlap combined and kept. Cohort entries are when an
individual was in *all* of the selected cohorts (or, when
`returnNonOverlappingCohorts` is `TRUE`, also separate mutually
exclusive cohorts for entries in only one cohort).

## Usage

``` r
intersectCohorts(
  cohort,
  cohortId = NULL,
  gap = 0,
  returnNonOverlappingCohorts = FALSE,
  keepOriginalCohorts = FALSE,
  name = tableName(cohort),
  .softValidation = FALSE
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- cohortId:

  Vector identifying which cohorts to include (`cohort_definition_id` or
  `cohort_name`). If `NULL`, all cohorts are included. Cohorts not
  included are removed from the cohort set, unless retained via
  arguments such as `keepOriginalCohorts = TRUE`, or excluded when
  `negate = TRUE`.

- gap:

  Number of days between two subsequent cohort entries to be merged in a
  single cohort record. Must be a single non-negative integerish numeric
  value (defaults to `0`). In `collapseCohorts` and `unionCohorts`,
  `Inf` merges all entries within the same observation period.

- returnNonOverlappingCohorts:

  `TRUE` or `FALSE`. If `FALSE`, only the intersection cohort containing
  entries present in all selected cohorts is returned. If `TRUE`,
  mutually exclusive cohorts for entries present in only one of the
  selected cohorts (named with the prefix `only_in_`) are also returned.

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

A cohort table containing the intersected cohort(s) (and, if requested,
non-overlapping `only_in_` cohorts and/or the original cohorts), written
to the CDM under `name`.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpW0yUUh/id_mds' already exists
#> ℹ Reading GiBleed tables.

cdm$cohort3 <- intersectCohorts(cohort = cdm$cohort2, name = "cohort3")

settings(cdm$cohort3)
#> # A tibble: 1 × 5
#>   cohort_definition_id cohort_name         gap cohort_1 cohort_2
#>                  <int> <chr>             <dbl>    <dbl>    <dbl>
#> 1                    1 cohort_1_cohort_2     0        1        1
# }
```

# Split cohorts based on time-windows

`timeWindowCohorts()` creates new cohorts by restricting existing cohort
records to one or more day-based time windows relative to each record's
`cohort_start_date`. For each selected cohort in `cohortId` and each
entry in `window`, `cohort_start_date` is shifted forward by the lower
bound and `cohort_end_date` is set to the earlier of the shifted upper
bound (or the original end date when the upper bound is infinite) and
the original `cohort_end_date`. Records whose new start date falls after
the original `cohort_end_date` are dropped and recorded in cohort
attrition. New cohorts are named `<target_cohort_name>_<window_name>`
and are bound with the original cohorts when `keepOriginalCohorts` is
`TRUE`.

## Usage

``` r
timeWindowCohorts(
  cohort,
  window,
  cohortId = NULL,
  keepOriginalCohorts = FALSE,
  name = tableName(cohort),
  .softValidation = FALSE
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- window:

  A list specifying the time windows (in days) used to split the cohort.
  Each element must be a numeric vector of length 2:
  `c(start_day, end_day)`, where the values are days since
  `cohort_start_date`. Use `Inf` as the end value to indicate a window
  that extends until the subject's `cohort_end_date`. If the list is
  named, window names will be used to identify the output cohorts

- cohortId:

  Vector identifying which cohorts to include (`cohort_definition_id` or
  `cohort_name`). If `NULL`, all cohorts are included. Cohorts not
  included are removed from the cohort set, unless retained via
  arguments such as `keepOriginalCohorts = TRUE`.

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
time-window cohorts (along with the original cohorts when
`keepOriginalCohorts` is `TRUE`). Its settings retain the original
setting columns plus `window` and `target_cohort_name`, and its
attrition records the rows retained within each window. If `cohortId` is
empty, an empty cohort table is returned with a warning; if `window` is
empty or the input cohort has no records, the subset specified by
`cohortId` is returned.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpfHpCbv/id_mds' already exists
#> ℹ Reading GiBleed tables.
# if "cohort1" contained pregnancy episodes, we can generate trimester-specific
# cohorts with this function
cdm$pregnancy_trimesters <- timeWindowCohorts(
  cohort = cdm$cohort1,
  window = list(
    "trimester_1" = c(0, 90),
    "trimester_2" = c(91,180),
    "trimester_3" = c(181, Inf)
  ),
  cohortId = NULL,
  keepOriginalCohorts = FALSE,
  name = "pregnancy_trimesters"
)
# }
```

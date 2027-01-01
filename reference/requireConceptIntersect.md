# Require cohort subjects to have (or not have) events of a concept list

`requireConceptIntersect()` filters a cohort table based on a
requirement that an individual is seen (or not seen) to have events
related to a concept list in some time window around an index date.

## Usage

``` r
requireConceptIntersect(
  cohort,
  conceptSet,
  window,
  intersections = c(1, Inf),
  cohortId = NULL,
  combinationCriteria = "all",
  indexDate = "cohort_start_date",
  targetStartDate = "event_start_date",
  targetEndDate = "event_end_date",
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

- conceptSet:

  A `conceptSet`, which can either be a `codelist` or a
  `conceptSetExpression` (validated with
  [`omopgenerics::validateConceptSetArgument()`](https://darwin-eu.github.io/omopgenerics/reference/validateConceptSetArgument.html)).
  Only one entry is allowed in
  [`measurementCohort()`](https://ohdsi.github.io/CohortConstructor/reference/measurementCohort.md).
  If empty,
  [`conceptCohort()`](https://ohdsi.github.io/CohortConstructor/reference/conceptCohort.md)
  and
  [`measurementCohort()`](https://ohdsi.github.io/CohortConstructor/reference/measurementCohort.md)
  return an empty cohort, and `requireConceptIntersect()` returns the
  input cohort.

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

The filtered `cohort_table` object stored as a non-temporary table under
`name` in the `cdm`, with updated attrition and cohort codelist for the
specified `cohortId` (cohorts not in `cohortId` are kept unchanged). If
`cohortId` is invalid or `conceptSet` is empty, the entry cohort is
returned unchanged after emitting a warning or message.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpfHpCbv/id_boq' already exists
#> ℹ Reading GiBleed tables.

cdm$cohort2 <- requireConceptIntersect(
  cohort = cdm$cohort1,
  conceptSet = list(a = 194152),
  window = c(-Inf, 0),
  name = "cohort2")
#> Warning: ! `codelist` cast to integers.
#> Warning: The following codelist concept IDs are not present in `cdm$concept`:
#> • a: 194152
#> Warning: The following codelist concept IDs are not present in `cdm$concept`:
#> • a: 194152
#> ! 1 concept(s) from domain NA eliminated as it is not supported.
#> ℹ Supported domains are: device, specimen, measurement, drug, condition,
#>   observation, procedure, episode, and visit.
# }
```

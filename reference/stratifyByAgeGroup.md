# Create a new cohort table stratified by age group

`stratifyByAgeGroup()` stratifies the input cohorts by age group.
Records with ages outside the specified bands are excluded. Cohort names
follow `<target_cohort_name>_<age_group>` in lowercase with spaces
replaced by underscores (e.g. `<target_cohort_name>_0_to_17`).

## Usage

``` r
stratifyByAgeGroup(
  cohort,
  ageGroup,
  cohortId = NULL,
  ageAtFirstEntry = FALSE,
  name = tableName(cohort)
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- ageGroup:

  A single list of age groups (unnamed or named in snake_case), e.g.
  `list(c(0, 17), c(18, 64), c(65, Inf))` or
  `list("child" = c(0, 17), "young_adult" = c(18, 64))`.

- cohortId:

  Vector identifying which cohorts to include (`cohort_definition_id` or
  `cohort_name`). If `NULL`, all cohorts are included. Cohorts not
  included are removed from the cohort set, unless retained via
  arguments such as `keepOriginalCohorts = TRUE`, or excluded when
  `negate = TRUE`.

- ageAtFirstEntry:

  `TRUE` or `FALSE`. If `FALSE`, age group is evaluated at each entry's
  `cohort_start_date`. If `TRUE`, age group is evaluated at each
  subject's first `cohort_start_date` within each cohort, keeping any
  subsequent entries associated with that initial age group.

- name:

  Name of the new cohort table created in the cdm object.

## Value

A `cohort_table` object in the CDM containing age-group stratified
cohorts.

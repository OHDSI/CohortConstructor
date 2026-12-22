# Helper for consistent documentation of `cohortId`.

Helper for consistent documentation of `cohortId`.

## Arguments

- cohortId:

  Vector identifying which cohorts to include (`cohort_definition_id` or
  `cohort_name`). If `NULL`, all cohorts are included. Cohorts not
  included are removed from the cohort set, unless retained via
  arguments such as `keepOriginalCohorts = TRUE`, or excluded when
  `negate = TRUE`.

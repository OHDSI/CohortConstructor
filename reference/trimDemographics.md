# Trim cohort on patient demographics

**\[deprecated\]**

`trimDemographics()` resets the cohort start and end dates and filters
records so that the specified demographic criteria (age range, sex,
minimum prior observation, and minimum future observation) are
satisfied.

## Usage

``` r
trimDemographics(
  cohort,
  cohortId = NULL,
  ageRange = NULL,
  sex = NULL,
  minPriorObservation = NULL,
  minFutureObservation = NULL,
  name = tableName(cohort)
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- cohortId:

  Vector identifying which cohorts to modify (cohort_definition_id or
  cohort_name). If NULL, all cohorts will be used; otherwise, only the
  specified cohorts will be modified, and the rest will remain
  unchanged.

- ageRange:

  A list of vectors specifying minimum and maximum age.

- sex:

  Can be "Both", "Male" or "Female".

- minPriorObservation:

  A minimum number of continuous prior observation days in the database.

- minFutureObservation:

  A minimum number of continuous future observation days in the
  database.

- name:

  Name of the new cohort table created in the cdm object.

## Value

A `cohort_table` with trimmed `cohort_start_date` and `cohort_end_date`
containing only records satisfying the demographic requirements, along
with updated cohort settings and attrition. If `cohortId` is invalid or
empty, a warning is issued and an empty `cohort_table` is returned.

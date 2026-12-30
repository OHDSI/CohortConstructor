# Create cohorts based on patient demographics

**\[deprecated\]**

`demographicsCohort()` creates a cohort table based on patient
characteristics. If and when an individual satisfies all the criteria
they enter the cohort. When they stop satisfying any of the criteria
their cohort entry ends.

## Usage

``` r
demographicsCohort(
  cdm,
  name,
  ageRange = NULL,
  sex = NULL,
  minPriorObservation = NULL
)
```

## Arguments

- cdm:

  A cdm reference.

- name:

  Name of the new cohort table created in the cdm object.

- ageRange:

  A list of vectors specifying minimum and maximum age.

- sex:

  Can be "Both", "Male" or "Female".

- minPriorObservation:

  A minimum number of continuous prior observation days in the database.

## Value

A cohort table (a `cohort_table` object) stored in `cdm` under `name`.

# Create cohorts based on patients birthday

`ageCohort()` creates a cohort table based on patient bithday. The
cohort entry and exit date will be the `nth` bithday of the individual.
cohort entry ends.

## Usage

``` r
ageCohort(
  cdm,
  name,
  age = 0,
  ageUnit = "years",
  cohortName = "birthday_{age}_{ageUnit}"
)
```

## Arguments

- cdm:

  A cdm reference.

- name:

  Name of the new cohort table created in the cdm object.

- age:

  Age of entry and exit to the cohort. Multiple values can be supplied.

- ageUnit:

  Unit for the age, it can either be *years* (default), or *days*.
  Multiple values can be supplied. Its length must be 1 or the same than
  `age`.

- cohortName:

  Names of the created cohort, you can provide glue patterns like:
  `cohort_{age}_{ageUnit}` or a vector with as many names as cohorts as
  created.

## Value

A cohort table object.

## Examples

``` r
# \donttest{
library(CohortConstructor)

cdm <- mockCohortConstructor()
#> ℹ Reading GiBleed tables.

cdm$cohort4 <- ageCohort(cdm = cdm, name = "cohort4", age = 2)

attrition(cdm$cohort4)
#> # A tibble: 3 × 7
#>   cohort_definition_id number_records number_subjects reason_id reason          
#>                  <int>          <int>           <int>     <int> <chr>           
#> 1                    1            100             100         1 All individuals…
#> 2                    1            100             100         2 Drop individual…
#> 3                    1              4               4         3 In observation …
#> # ℹ 2 more variables: excluded_records <int>, excluded_subjects <int>

# Can also create multiple age cohorts

cdm$cohort5 <- ageCohort(
  cdm = cdm,
  name = "cohort5",
  age = c(15, 3),
  ageUnit = c("days", "years")
)

attrition(cdm$cohort5)
#> # A tibble: 6 × 7
#>   cohort_definition_id number_records number_subjects reason_id reason          
#>                  <int>          <int>           <int>     <int> <chr>           
#> 1                    1            100             100         1 All individuals…
#> 2                    1            100             100         2 Drop individual…
#> 3                    1              0               0         3 In observation …
#> 4                    2            100             100         1 All individuals…
#> 5                    2            100             100         2 Drop individual…
#> 6                    2              6               6         3 In observation …
#> # ℹ 2 more variables: excluded_records <int>, excluded_subjects <int>
# }
```

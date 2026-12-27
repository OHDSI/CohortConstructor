# Create cohorts based on patient demographics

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

## Examples

``` r
# \donttest{
library(CohortConstructor)

cdm <- mockCohortConstructor()
#> ℹ Reading GiBleed tables.

cohort <-  cdm |>
    demographicsCohort(name = "cohort3", ageRange = c(18,40), sex = "Male")
#> ℹ Building new trimmed cohort
#> Adding demographics information
#> Creating initial cohort
#> Trim age
#> ✔ Cohort trimmed

attrition(cohort)
#> # A tibble: 3 × 7
#>   cohort_definition_id number_records number_subjects reason_id reason          
#>                  <int>          <int>           <int>     <int> <chr>           
#> 1                    1            100             100         1 Initial qualify…
#> 2                    1             56              56         2 Sex requirement…
#> 3                    1             43              43         3 Age requirement…
#> # ℹ 2 more variables: excluded_records <int>, excluded_subjects <int>

# Can also create multiple demographic cohorts, and add minimum prior history requirements.

cohort <- cdm |>
    demographicsCohort(name = "cohort4",
    ageRange = list(c(0, 19),c(20, 64),c(65, 150)),
    sex = c("Male", "Female", "Both"),
    minPriorObservation = 365)
#> ℹ Building new trimmed cohort
#> Adding demographics information
#> Creating initial cohort
#> Trim age
#> ✔ Cohort trimmed
#> ℹ Building new trimmed cohort
#> Adding demographics information
#> Creating initial cohort
#> Trim prior observation
#> ✔ Cohort trimmed

attrition(cohort)
#> # A tibble: 36 × 7
#>    cohort_definition_id number_records number_subjects reason_id reason         
#>                   <int>          <int>           <int>     <int> <chr>          
#>  1                    1            100             100         1 Initial qualif…
#>  2                    1             56              56         2 Sex requiremen…
#>  3                    1             26              26         3 Age requiremen…
#>  4                    1             23              23         4 Prior observat…
#>  5                    2            100             100         1 Initial qualif…
#>  6                    2             44              44         2 Sex requiremen…
#>  7                    2             26              26         3 Age requiremen…
#>  8                    2             25              25         4 Prior observat…
#>  9                    3            100             100         1 Initial qualif…
#> 10                    3            100             100         2 Sex requiremen…
#> # ℹ 26 more rows
#> # ℹ 2 more variables: excluded_records <int>, excluded_subjects <int>
# }
```

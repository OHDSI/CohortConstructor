# Create cohorts based on patient age ranges

`ageCohort()` creates a cohort table based on patient age ranges. Each
range `c(min_age, max_age)` starts on the date the individual reaches
`min_age` (or `observation_period_start_date` when
`inObservationAtMinAge = FALSE` and they enter observation partway
through the range) and ends the day before reaching `max_age + 1` or at
`observation_period_end_date`, whichever comes first.

## Usage

``` r
ageCohort(
  cdm,
  name,
  ageRange = list(c(0, 150)),
  ageUnit = "years",
  inObservationAtMinAge = FALSE,
  cohortName = "age_{min_age}_{max_age}_{age_unit}",
  reason = "Age requirement: {minAge} to {maxAge} {ageUnit}"
)
```

## Arguments

- cdm:

  A cdm reference.

- name:

  Name of the new cohort table created in the cdm object.

- ageRange:

  A length-2 numeric vector or a list of length-2 numeric vectors
  defining inclusive age ranges (e.g., `list(c(0, 17), c(18, 30))`).
  `Inf` is supported as the upper bound.

- ageUnit:

  Unit for `ageRange`: either `"years"` (default) or `"days"`.

- inObservationAtMinAge:

  Logical. If `FALSE`, individuals entering observation partway through
  an age range join when they enter the data source and may re-enter
  across multiple observation periods. If `TRUE`, individuals must be in
  observation on the date they reach `min_age`.

- cohortName:

  Names of the created cohorts. Accepts a glue pattern using
  `{min_age}`, `{max_age}`, and `{age_unit}`, or a character vector with
  one name per age range.

- reason:

  Character string of length 1 or glue expression that is used to append
  one line in the attrition table. Glue statement can contain:
  `{ageRange}`, `{atFirst}`. After gluing it must produce a length 1
  character.

## Value

A cohort table (a `cohort_table` object) stored in `cdm` under `name`.

## Examples

``` r
# \donttest{
library(CohortConstructor)

cdm <- mockCohortConstructor()
#> ℹ Reading GiBleed tables.

# Age ranges in years
cdm$cohort1 <- ageCohort(
  cdm = cdm,
  name = "cohort1",
  ageRange = list(c(0, 17), c(18, 30))
)
#> Warning: ! There already exist a table named `cohort1`. It will be overwritten.
#> ℹ Building age cohort
#> ✔ Age cohort created

# Age ranges in days
cdm$cohort2 <- ageCohort(
  cdm = cdm,
  name = "cohort2",
  ageRange = list(c(0, 30), c(31, 365)),
  ageUnit = "days"
)
#> Warning: ! There already exist a table named `cohort2`. It will be overwritten.
#> ℹ Building age cohort
#> ✔ Age cohort created
# }
```

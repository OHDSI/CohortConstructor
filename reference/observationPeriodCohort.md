# Create cohorts from observation periods

`observationPeriodCohort()` creates cohorts based on observation periods
in `cdm$observation_period`. Each entry starts on
`observation_period_start_date + minPriorObservation` (from
`dateRange[1]` onwards) and ends on `observation_period_end_date` (or,
if earlier, `dateRange[2]` when given).

## Usage

``` r
observationPeriodCohort(
  cdm,
  name,
  dateRange = as.Date(c(NA, NA)),
  minPriorObservation = 0L,
  cohortName = "observation_period_{min_prior_observation}",
  reason =
    "Observation period ({startDate} to {endDate}), min prior observation: {minPriorObservation} days"
)
```

## Arguments

- cdm:

  A cdm reference.

- name:

  Name of the new cohort table created in the cdm object.

- dateRange:

  A `Date` vector of length 2 giving the lower and upper bounds to which
  cohort dates are trimmed (use `NA` for an unbounded side).

- minPriorObservation:

  A numeric vector giving the minimum number of days of prior
  observation required (counted from `observation_period_start_date`)
  after which patients enter the cohort. If multiple values are given,
  one cohort is created for each.

- cohortName:

  Names of the created cohorts. Accepts a glue pattern using
  `{min_prior_observation}` (or `{minPriorObservation}`), or a character
  vector with one name per value in `minPriorObservation`.

- reason:

  Character string of length 1 or glue expression that is used to append
  one line in the attrition table. Glue statement can contain:
  `{startDate}`, `{endDate}`, `{minPriorObservation}`. After gluing it
  must produce a length 1 character.

## Value

A cohort table (a `cohort_table` object) stored in `cdm` under `name`.

## Examples

``` r
# \donttest{
library(CohortConstructor)

cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpUQ9bqX/id_mds' already exists
#> ℹ Reading GiBleed tables.

cdm$obs_cohort <- observationPeriodCohort(
  cdm = cdm,
  name = "obs_cohort",
  dateRange = as.Date(c("2015-01-01", "2020-12-31")),
  minPriorObservation = c(0, 365)
)
#> ℹ Building observation period cohort
#> ✔ Observation period cohort created
# }
```

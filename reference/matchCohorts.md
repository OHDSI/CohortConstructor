# Generate a new matched cohort

`matchCohorts()` generates a new cohort matched to individuals in an
existing cohort. Individuals can be matched based on year of birth and
sex. Matching is done at the record level, so if individuals have
multiple cohort entries they can be matched to different individuals for
each of their records.

Two new cohorts will be created when matching. The first is those cohort
entries which were matched (`"_sampled"` is added to the original cohort
name for this cohort). The other is the matches found from the database
population (`"_matched"` is added to the original cohort name for this
cohort).

## Usage

``` r
matchCohorts(
  cohort,
  cohortId = NULL,
  matchSex = TRUE,
  matchYearOfBirth = TRUE,
  ratio = 1,
  keepOriginalCohorts = FALSE,
  name = tableName(cohort),
  .softValidation = FALSE
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- cohortId:

  Vector identifying which cohorts to include (`cohort_definition_id` or
  `cohort_name`). If `NULL`, all cohorts are included. Cohorts not
  included are removed from the cohort set, unless retained via
  arguments such as `keepOriginalCohorts = TRUE`, or excluded when
  `negate = TRUE`.

- matchSex:

  `TRUE` or `FALSE`. If TRUE, matched on sex.

- matchYearOfBirth:

  `TRUE` or `FALSE`. If TRUE, matched on year of birth.

- ratio:

  Numeric of length 1 (`>= 0`) specifying the number of allowed matches
  per record in the target cohort. Must be at least `1`.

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

A `cohort_table` object stored in the `cdm` containing the matched
target (`"_sampled"`) and control (`"_matched"`) cohorts, plus the
original cohorts when `keepOriginalCohorts = TRUE`. Cohort settings
include the additional columns `target_table_name`, `target_cohort_id`,
`target_cohort_name`, `match_sex`, `match_year_of_birth`, and
`match_status`. Returns an empty cohort table with a warning if
`cohortId` is empty or invalid.

## Details

For each target cohort, `matchCohorts()` removes cases from the database
population, randomly pairs eligible controls with target records sharing
the same matching characteristics (sex and/or year of birth), keeps only
controls who are in observation on their paired target record's start
date, and caps the number of controls per target record at `ratio`.
Target records with no eligible control in observation are excluded.

To speed up matching when multiple cohorts are processed together, the
same random ordering of the database population is reused across all
cohorts in the call. This means the same individuals are more likely to
be selected as controls across different cohorts. Each matched cohort is
still a valid random sample on its own, but if you need completely
independent control groups across cohorts, run `matchCohorts()`
separately for each `cohortId`.

## Examples

``` r
# \donttest{
library(CohortConstructor)
library(dplyr)
#> 
#> Attaching package: ‘dplyr’
#> The following objects are masked from ‘package:stats’:
#> 
#>     filter, lag
#> The following objects are masked from ‘package:base’:
#> 
#>     intersect, setdiff, setequal, union
cdm <- mockCohortConstructor()
#> ℹ Reading GiBleed tables.
cdm$new_matched_cohort <- cdm$cohort2 |>
  matchCohorts(
    name = "new_matched_cohort",
    cohortId = 2,
    matchSex = TRUE,
    matchYearOfBirth = TRUE,
    ratio = 1)
#> Starting matching
#> ℹ Creating copy of target cohort.
#> • 1 cohort to be matched.
#> ℹ Preparing pre-shuffled population strata and filtering unmatched target
#>   records.
#> • Matching target and control per cohort
#> • Excluding target records whose pair is not in observation
#> Binding cohorts
#> ✔ Done
cdm$new_matched_cohort
#> # A tibble: 8 × 5
#>   cohort_definition_id subject_id cohort_start_date cohort_end_date cluster_id
#> *                <int>      <int> <date>            <date>               <int>
#> 1                    1         87 2008-01-31        2009-05-20               5
#> 2                    1         73 2000-06-08        2006-12-11              14
#> 3                    1         49 2008-10-02        2009-02-01              17
#> 4                    1         19 2007-03-11        2007-04-04              30
#> 5                    2         98 2008-10-02        2015-11-08              17
#> 6                    2         63 2000-06-08        2006-07-25              14
#> 7                    2          9 2007-03-11        2018-12-23              30
#> 8                    2         48 2008-01-31        2012-02-18               5
# }
```

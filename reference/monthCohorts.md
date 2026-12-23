# Generate a new cohort table restricting cohort entries to months of certain years

`monthCohorts()` splits a cohort into multiple cohorts, one for each
calendar month (1–12) within the specified year range. For each month
and selected cohort, `cohort_start_date` and `cohort_end_date` are
trimmed to fall within the calendar month (including leap years), and
records outside the month are excluded. New cohorts are named by
appending `_<year>_<month>` (zero-padded) to the original cohort name,
with attrition updated and cohort codelists retained.

## Usage

``` r
monthCohorts(
  cohort,
  years = c(NA, NA),
  cohortId = NULL,
  name = tableName(cohort),
  .softValidation = FALSE
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- years:

  Length-2 numeric (integerish) vector `c(min_year, max_year)`
  specifying the inclusive lower and upper year bounds. Use `NA` for
  either bound to leave it unrestricted (inferred from the cohort's
  minimum `cohort_start_date` or maximum `cohort_end_date`). Defaults to
  `c(NA, NA)` (no restriction).

- cohortId:

  Vector identifying which cohorts to include (`cohort_definition_id` or
  `cohort_name`). If `NULL`, all cohorts are included. Cohorts not
  included are removed from the cohort set, unless retained via
  arguments such as `keepOriginalCohorts = TRUE`, or excluded when
  `negate = TRUE`.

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

A cohort table (`cohort_table` object) containing one cohort for each
month of each year in the resolved range and selected `cohortId`, with
`year`, `month`, `target_cohort_name`, and `target_cohort_definition_id`
added to its settings. Returns an empty cohort table (with a warning) if
`cohortId` is empty or if no records fall within the resolved year
bounds.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpdlkGAt/id_mds' already exists
#> ℹ Reading GiBleed tables.

cdm$cohort1 <- cdm$cohort1 |>
  monthCohorts(years = c(2000, 2000))
#> Warning: The `name` argument was not provided.
#> ℹ The original "cohort1" table will be overwritten.
#> ℹ To avoid this, set `name = '<new_table_name>'` in your function call.

settings(cdm$cohort1)
#> # A tibble: 12 × 6
#>    cohort_definition_id cohort_name      target_cohort_definition_id  year month
#>                   <int> <chr>                                  <int> <int> <int>
#>  1                    1 cohort_1_2000_01                           1  2000     1
#>  2                    2 cohort_1_2000_02                           1  2000     2
#>  3                    3 cohort_1_2000_03                           1  2000     3
#>  4                    4 cohort_1_2000_04                           1  2000     4
#>  5                    5 cohort_1_2000_05                           1  2000     5
#>  6                    6 cohort_1_2000_06                           1  2000     6
#>  7                    7 cohort_1_2000_07                           1  2000     7
#>  8                    8 cohort_1_2000_08                           1  2000     8
#>  9                    9 cohort_1_2000_09                           1  2000     9
#> 10                   10 cohort_1_2000_10                           1  2000    10
#> 11                   11 cohort_1_2000_11                           1  2000    11
#> 12                   12 cohort_1_2000_12                           1  2000    12
#> # ℹ 1 more variable: target_cohort_name <chr>
# }
```

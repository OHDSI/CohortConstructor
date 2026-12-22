# Set cohort end date to death date

This function changes cohort end date to the subject's death date. If no
death is recorded, the original cohort end date is retained unless
`requireDeath = TRUE`, in which case the record is excluded. In the case
where this generates overlapping records in the cohort, those
overlapping entries are merged. Any extra columns in the cohort table
are dropped.

## Usage

``` r
exitAtDeath(
  cohort,
  cohortId = NULL,
  requireDeath = FALSE,
  name = tableName(cohort),
  .softValidation = FALSE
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

- requireDeath:

  A single logical value (default `FALSE`). If `TRUE`, cohort records
  for subjects without a death record are dropped; if `FALSE`, their end
  date is left as is.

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

A `cohort_table` object stored in the CDM under `name`, with cohort end
dates updated to the death date and overlapping periods merged. Extra
columns are dropped, cohorts not selected by `cohortId` remain
unchanged, and cohort attrition is updated. If no valid `cohortId` is
provided, a warning is issued and the entry cohort is returned under
`name`.

## Examples

``` r
# \donttest{
library(PatientProfiles)
library(CohortConstructor)
cdm <- mockPatientProfiles()
cdm$cohort1 |> exitAtDeath()
#> Warning: The `name` argument was not provided.
#> ℹ The original "cohort1" table will be overwritten.
#> ℹ To avoid this, set `name = '<new_table_name>'` in your function call.
#> Warning: There was 1 warning in `dplyr::summarise()`.
#> ℹ In argument: `days = min(.data$start, na.rm = TRUE)`.
#> Caused by warning in `min()`:
#> ! no non-missing arguments to min; returning Inf
#> # A tibble: 10 × 4
#>    cohort_definition_id subject_id cohort_start_date cohort_end_date
#>  *                <int>      <int> <date>            <date>         
#>  1                    1          1 1963-05-13        1963-12-09     
#>  2                    1          4 1954-07-14        1955-08-13     
#>  3                    2          2 1938-03-18        1941-07-05     
#>  4                    2          6 1988-05-21        1989-09-19     
#>  5                    2          7 1938-12-07        1975-08-15     
#>  6                    2          8 1979-05-13        1991-02-15     
#>  7                    3          3 1967-10-04        1971-08-24     
#>  8                    3          5 1948-01-21        1986-05-26     
#>  9                    3          9 1954-11-24        1964-02-07     
#> 10                    3         10 1947-11-28        1948-07-31     
# }
```

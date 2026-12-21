# Trim cohort dates to be within a date range

`trimToDateRange()` resets the cohort start and end date based on the
specified date range.

## Usage

``` r
trimToDateRange(
  cohort,
  dateRange,
  cohortId = NULL,
  startDate = "cohort_start_date",
  endDate = "cohort_end_date",
  .softValidation = FALSE,
  reason = c("{startDate} trimmed >= {dateRange[1]}",
    "{endDate} trimmed <= {dateRange[2]}"),
  name = tableName(cohort)
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- dateRange:

  A window of time during which the start and end date must have been
  observed.

- cohortId:

  Vector identifying which cohorts to modify (cohort_definition_id or
  cohort_name). If NULL, all cohorts will be used; otherwise, only the
  specified cohorts will be modified, and the rest will remain
  unchanged.

- startDate:

  Variable with earliest date.

- endDate:

  Variable with latest date.

- .softValidation:

  Whether to perform a soft validation of consistency. If set to FALSE
  four additional checks will be performed: 1) a check that cohort end
  date is not before cohort start date, 2) a check that there are no
  missing values in required columns, 3) a check that cohort duration is
  all within observation period, and 4) that there are no overlapping
  cohort entries

- reason:

  Character vector with one reason per supplied date bound, in
  lower-then-upper order, or a glue expression producing one reason per
  bound. Glue expressions can contain `{startDate}`, `{endDate}`, and
  `{dateRange}`.

- name:

  Name of the new cohort table created in the cdm object.

## Value

The cohort table with record timings updated to only be within the date
range. Any records with all time outside of the range will have been
dropped.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpBHEZmo/id_xab' already exists
#> ℹ Reading GiBleed tables.

cdm$cohort2 <- cdm$cohort1 |>
  trimToDateRange(
    startDate = "cohort_start_date",
    endDate = "cohort_end_date",
    dateRange = as.Date(c("2015-01-01", "2015-12-31")),
    name = "cohort2"
  )

cdm$cohort1 <- cdm$cohort1 |>
  trimToDateRange(
    dateRange = as.Date(c(NA, "2015-12-31"))
  )
#> Warning: The `name` argument was not provided.
#> ℹ The original "cohort1" table will be overwritten.
#> ℹ To avoid this, set `name = '<new_table_name>'` in your function call.
# }
```

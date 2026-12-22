# Add an index to a cohort table

Adds an index on subject_id and cohort_start_date to a cohort table.
Note, currently only indexes will be added if the table is in a postgres
database.

## Usage

``` r
addCohortTableIndex(cohort)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

## Value

The validated `cohort` table (a `cohort_table` object), with an index
added to the underlying database table when supported.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> ℹ Attempting download with timeout = 120 seconds.
#> ℹ Reading GiBleed tables.
cdm$cohort1 <- addCohortTableIndex(cdm$cohort1)
# }
```

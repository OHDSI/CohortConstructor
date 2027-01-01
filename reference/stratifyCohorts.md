# Create a new cohort table from stratifying an existing one

`stratifyCohorts()` creates new cohorts by splitting existing cohorts
according to specified columns in `cohort`. Settings, attrition, and
codelist attributes are updated for each resulting stratum, with
`target_cohort_id`, `target_cohort_name`, `target_cohort_table_name`,
and `strata_columns` added to settings (overwriting any conflicting
columns with an informational message). If `strata` is empty or the
cohort has no records,
[`subsetCohorts()`](https://ohdsi.github.io/CohortConstructor/reference/subsetCohorts.md)
is returned instead; if `cohortId` is empty or invalid, a warning is
issued and an empty cohort table is returned.

## Usage

``` r
stratifyCohorts(
  cohort,
  strata,
  cohortId = NULL,
  removeStrata = TRUE,
  name = tableName(cohort),
  .softValidation = TRUE
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- strata:

  A list of character vectors (or a single character vector, which is
  wrapped in a list) naming columns in `cohort` to stratify by. Each
  element defines a separate stratification combination; if empty, no
  stratification is applied.

- cohortId:

  Vector identifying which cohorts to include (`cohort_definition_id` or
  `cohort_name`). If `NULL`, all cohorts are included. Cohorts not
  included are removed from the cohort set, unless retained via
  arguments such as `keepOriginalCohorts = TRUE`.

- removeStrata:

  `TRUE` or `FALSE`. If `TRUE` strata columns will be removed from the
  final cohort table. If `FALSE` they will be kept.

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

A `cohort_table` object in the CDM containing the stratified cohorts
under `name`, with updated settings, attrition, and codelist attributes.
If `cohortId` is empty or invalid, an empty `cohort_table` is returned
with a warning.

## Examples

``` r
# \donttest{
library(CohortConstructor)
library(PatientProfiles)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpfHpCbv/id_diu' already exists
#> ℹ Reading GiBleed tables.

cdm$my_cohort <- cdm$cohort1 |>
  addAge(ageGroup = list("child" = c(0, 17), "adult" = c(18, Inf))) |>
  addSex(name = "my_cohort") |>
  stratifyCohorts(
    strata = list("sex", c("sex", "age_group")), name = "my_cohort"
  )

cdm$my_cohort
#> # A tibble: 108 × 5
#>    cohort_definition_id subject_id cohort_start_date cohort_end_date   age
#>  *                <int>      <int> <date>            <date>          <dbl>
#>  1                    1          1 2005-05-25        2006-08-20          7
#>  2                    2          2 1987-06-29        1990-01-03         24
#>  3                    1          6 2014-03-30        2015-02-21         53
#>  4                    2          7 2018-04-07        2018-04-25         31
#>  5                    1         10 2008-12-27        2010-04-02         10
#>  6                    2         13 2010-12-10        2011-06-29         22
#>  7                    2         14 1995-02-12        2002-11-12         17
#>  8                    1         15 2009-04-01        2009-11-09         36
#>  9                    1         17 2008-06-28        2008-12-28         56
#> 10                    2         18 2019-08-14        2019-08-15         51
#> # ℹ 98 more rows

settings(cdm$my_cohort)
#> # A tibble: 6 × 8
#>   cohort_definition_id cohort_name           target_cohort_id target_cohort_name
#>                  <int> <chr>                            <int> <chr>             
#> 1                    1 cohort_1_female                      1 cohort_1          
#> 2                    2 cohort_1_male                        1 cohort_1          
#> 3                    3 cohort_1_female_adult                1 cohort_1          
#> 4                    4 cohort_1_female_child                1 cohort_1          
#> 5                    5 cohort_1_male_adult                  1 cohort_1          
#> 6                    6 cohort_1_male_child                  1 cohort_1          
#> # ℹ 4 more variables: target_cohort_table_name <chr>, strata_columns <chr>,
#> #   sex <chr>, age_group <chr>

attrition(cdm$my_cohort)
#> # A tibble: 16 × 7
#>    cohort_definition_id number_records number_subjects reason_id reason         
#>                   <int>          <int>           <int>     <int> <chr>          
#>  1                    1             54              54         1 Initial qualif…
#>  2                    1             25              25         2 filter strata:…
#>  3                    2             54              54         1 Initial qualif…
#>  4                    2             29              29         2 filter strata:…
#>  5                    3             54              54         1 Initial qualif…
#>  6                    3             25              25         2 filter strata:…
#>  7                    3             14              14         3 filter strata:…
#>  8                    4             54              54         1 Initial qualif…
#>  9                    4             25              25         2 filter strata:…
#> 10                    4             11              11         3 filter strata:…
#> 11                    5             54              54         1 Initial qualif…
#> 12                    5             29              29         2 filter strata:…
#> 13                    5             24              24         3 filter strata:…
#> 14                    6             54              54         1 Initial qualif…
#> 15                    6             29              29         2 filter strata:…
#> 16                    6              5               5         3 filter strata:…
#> # ℹ 2 more variables: excluded_records <int>, excluded_subjects <int>
# }
```

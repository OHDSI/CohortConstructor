# Create a new cohort table stratified by sex (Female and Male)

`stratifyBySex()` stratifies the input cohorts by sex. Both
`<target_cohort_name>_female` and `<target_cohort_name>_male` cohorts
are returned.

## Usage

``` r
stratifyBySex(
  cohort,
  cohortId = NULL,
  name = tableName(cohort),
  .softValidation = TRUE
)
```

## Arguments

- cohort:

  A cohort table in a cdm reference.

- cohortId:

  Vector identifying which cohorts to include (`cohort_definition_id` or
  `cohort_name`). If `NULL`, all cohorts are included. Cohorts not
  included are removed from the cohort set, unless retained via
  arguments such as `keepOriginalCohorts = TRUE`.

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

A `cohort_table` object in the CDM containing sex stratified cohorts.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> ℹ Reading GiBleed tables.

cdm$cohort1_sex <- stratifyBySex(cdm$cohort1, name = "cohort1_sex")

cdm$cohort1_sex
#> # A tibble: 54 × 4
#>    cohort_definition_id subject_id cohort_start_date cohort_end_date
#>  *                <int>      <int> <date>            <date>         
#>  1                    1          1 2005-05-25        2006-08-20     
#>  2                    2          2 1987-06-29        1990-01-03     
#>  3                    1          6 2014-03-30        2015-02-21     
#>  4                    2          7 2018-04-07        2018-04-25     
#>  5                    1         10 2008-12-27        2010-04-02     
#>  6                    2         13 2010-12-10        2011-06-29     
#>  7                    2         14 1995-02-12        2002-11-12     
#>  8                    1         15 2009-04-01        2009-11-09     
#>  9                    1         17 2008-06-28        2008-12-28     
#> 10                    2         18 2019-08-14        2019-08-15     
#> # ℹ 44 more rows
settings(cdm$cohort1_sex)
#> # A tibble: 2 × 7
#>   cohort_definition_id cohort_name     target_cohort_id target_cohort_name
#>                  <int> <chr>                      <int> <chr>             
#> 1                    1 cohort_1_female                1 cohort_1          
#> 2                    2 cohort_1_male                  1 cohort_1          
#> # ℹ 3 more variables: target_cohort_table_name <chr>, strata_columns <chr>,
#> #   sex <chr>
attrition(cdm$cohort1_sex)
#> # A tibble: 4 × 7
#>   cohort_definition_id number_records number_subjects reason_id reason          
#>                  <int>          <int>           <int>     <int> <chr>           
#> 1                    1             54              54         1 Initial qualify…
#> 2                    1             25              25         2 Not female      
#> 3                    2             54              54         1 Initial qualify…
#> 4                    2             29              29         2 Not male        
#> # ℹ 2 more variables: excluded_records <int>, excluded_subjects <int>
# }
```

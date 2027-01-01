# Create cohorts based on a concept set

`conceptCohort()` creates a cohort table from patient records from the
clinical tables in the OMOP CDM.

The following tables are currently supported for creating concept
cohorts:

- condition_occurrence

- device_exposure

- drug_exposure

- measurement

- observation

- procedure_occurrence

- visit_occurrence

Cohort duration is based on record start and end (e.g.
condition_start_date and condition_end_date for records coming from the
condition_occurrence tables). So that the resulting table satisfies the
requirements of an OMOP CDM cohort table:

- Cohort entries will not overlap. Overlapping records will be combined
  based on the overlap argument.

- Cohort entries will not go out of observation. If a record starts
  outside of an observation period it will be silently ignored unless
  `useRecordsBeforeObservation` is `TRUE`. If a record ends outside of
  an observation period it will be trimmed so as to end at the preceding
  observation period end date.

## Usage

``` r
conceptCohort(
  cdm,
  conceptSet,
  name,
  exit = "event_end_date",
  overlap = "merge",
  tableName = NULL,
  typeConceptId = NULL,
  useRecordsBeforeObservation = FALSE,
  useSourceFields = FALSE,
  subsetCohort = NULL,
  subsetCohortId = NULL,
  reason = "Concept set: {concept_set}"
)
```

## Arguments

- cdm:

  A cdm reference.

- conceptSet:

  A `conceptSet`, which can either be a `codelist` or a
  `conceptSetExpression` (validated with
  [`omopgenerics::validateConceptSetArgument()`](https://darwin-eu.github.io/omopgenerics/reference/validateConceptSetArgument.html)).
  Only one entry is allowed in
  [`measurementCohort()`](https://ohdsi.github.io/CohortConstructor/reference/measurementCohort.md).
  If empty, `conceptCohort()` and
  [`measurementCohort()`](https://ohdsi.github.io/CohortConstructor/reference/measurementCohort.md)
  return an empty cohort, and
  [`requireConceptIntersect()`](https://ohdsi.github.io/CohortConstructor/reference/requireConceptIntersect.md)
  returns the input cohort.

- name:

  Name of the new cohort table created in the cdm object.

- exit:

  How the cohort end date is defined. Can be either `"event_end_date"`
  (default) or `"event_start_date"`.

- overlap:

  How to deal with overlapping records. In all cases cohort start is set
  as the earliest start date. If `"merge"` (default), cohort end is the
  latest end date (or duplicate records are dropped when
  `exit = "event_start_date"`). If `"extend"`, cohort end date is set by
  adding together the total days from each of the overlapping records.

- tableName:

  Character vector with names of OMOP tables to search for records of
  the concepts provided. If `NULL` (default), each concept is searched
  in its assigned domain in the `concept` table.

- typeConceptId:

  Integerish numeric vector of type concept IDs used to subset tables.
  See:
  https://athena.ohdsi.org/search-terms/terms?conceptClass=Type+Concept.
  If `NULL` (default) no filtering is applied; if an empty non-`NULL`
  vector is provided, an empty cohort is returned.

- useRecordsBeforeObservation:

  If FALSE, only records that fall entirely (start and end) within an
  observation period are used. If TRUE, records that start before an
  observation period are included by shifting their start date to the
  beginning of the individual's subsequent observation period, and
  records that start or end outside an observation period are trimmed so
  that cohort records fall entirely within the corresponding observation
  period.

- useSourceFields:

  If TRUE, the source concept_id fields will also be used when
  identifying relevant clinical records. If FALSE, only the standard
  concept_id fields will be used.

- subsetCohort:

  A single character string referring to a cohort table or a cdm table
  (containing a `person_id` or `subject_id` column) in `cdm` containing
  individuals for whom cohorts will be generated. Only individuals in
  this table will appear in the generated cohort. If `NULL` (default),
  no subsetting is applied.

- subsetCohortId:

  Optional. Specifies cohort IDs from the `subsetCohort` table to
  include. If none are provided, all cohorts from the `subsetCohort` are
  included. Ignored with a warning when `subsetCohort` is a cdm table
  rather than a cohort table.

- reason:

  Character vector of length 1 or with one reason per concept set, or a
  glue expression producing those reasons. Glue expressions can contain:
  `{concept_set}`.

## Value

A `cohort_table` object (`cdm[[name]]`) containing columns
`cohort_definition_id`, `subject_id`, `cohort_start_date`, and
`cohort_end_date`, along with cohort attributes (set, attrition, and
codelist). Returns an empty `cohort_table` if no matching records are
found or if `conceptSet`, `typeConceptId`, or the filtered
`subsetCohort` is empty.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> Warning: '/tmp/RtmpfHpCbv/id_mds' already exists
#> ℹ Reading GiBleed tables.

cdm$cohort <- conceptCohort(cdm = cdm, conceptSet = list(a = 444074), name = "cohort")
#> Warning: ! `codelist` cast to integers.
#> Warning: The following codelist concept IDs are not present in `cdm$concept`:
#> • a: 444074
#> ✖ Domain NA (1 concept) excluded because it is not supported.
#> ℹ No cohort entries found, returning empty cohort table.

cdm$cohort |>
  attrition()
#> # A tibble: 1 × 7
#>   cohort_definition_id number_records number_subjects reason_id reason        
#>                  <int>          <int>           <int>     <int> <chr>         
#> 1                    1              0               0         1 Concept set: a
#> # ℹ 2 more variables: excluded_records <int>, excluded_subjects <int>

# Create a cohort based on a concept set. The cohort exit is set to the event start date.
# If two records overlap, the cohort end date is set as the sum of the duration of
# all overlapping records. Only individuals included in the existing `cohort` will be considered.

conceptSet <- list(
  "nitrogen" = c(35604434, 35604439),
  "potassium" = c(40741270, 42899580, 44081436)
)

cdm$study_cohort <- conceptCohort(cdm = cdm,
                                  conceptSet = conceptSet,
                                  name = "study_cohort",
                                  exit = "event_start_date",
                                  overlap = "extend",
                                  subsetCohort = "cohort")
#> Warning: ! `codelist` cast to integers.
#> Warning: The following codelist concept IDs are not present in `cdm$concept`:
#> • nitrogen: 35604434, 35604439
#> • potassium: 40741270, 42899580, 44081436
#> Warning: There are no individuals in the `subsetCohort` and `subsetCohortId` provided.
#> Returning empty cohort.

cdm$study_cohort |>
  attrition()
#> # A tibble: 2 × 7
#>   cohort_definition_id number_records number_subjects reason_id reason          
#>                  <int>          <int>           <int>     <int> <chr>           
#> 1                    1              0               0         1 Concept set: ni…
#> 2                    2              0               0         1 Concept set: po…
#> # ℹ 2 more variables: excluded_records <int>, excluded_subjects <int>
# }
```

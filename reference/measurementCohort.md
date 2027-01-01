# Create measurement-based cohorts

`measurementCohort()` creates cohorts based on patient records from the
measurement or observation tables. It extends the function
[`conceptCohort()`](https://ohdsi.github.io/CohortConstructor/reference/conceptCohort.md)
by allowing users to specify measurement values associated with those
records.

This function supports both concept-based and value-based filtering:

- Either `valueAsConcept` or `valueAsNumber` must be provided.

- If one of them is specified (not NULL), only records that satisfy that
  filter will be included.

- If both are provided, records that meet *either* filter will be
  included.

## Usage

``` r
measurementCohort(
  cdm,
  conceptSet,
  name,
  valueAsConcept = NULL,
  valueAsNumber = NULL,
  tableName = NULL,
  typeConceptId = NULL,
  useRecordsBeforeObservation = FALSE,
  useSourceFields = FALSE,
  subsetCohort = NULL,
  subsetCohortId = NULL,
  reason = "Measurement: {cohort_name}"
)
```

## Arguments

- cdm:

  A cdm reference.

- conceptSet:

  A `conceptSet`, which can either be a `codelist` or a
  `conceptSetExpression` (validated with
  [`omopgenerics::validateConceptSetArgument()`](https://darwin-eu.github.io/omopgenerics/reference/validateConceptSetArgument.html)).
  Only one entry is allowed in `measurementCohort()`. If empty,
  [`conceptCohort()`](https://ohdsi.github.io/CohortConstructor/reference/conceptCohort.md)
  and `measurementCohort()` return an empty cohort, and
  [`requireConceptIntersect()`](https://ohdsi.github.io/CohortConstructor/reference/requireConceptIntersect.md)
  returns the input cohort.

- name:

  Name of the new cohort table created in the cdm object.

- valueAsConcept:

  A named list defining cohorts based on measurement values as concept
  IDs. Each element name defines the name of cohort to create, and its
  value is a vector of concept IDs used to filter measurements by
  `value_as_concept_id`. If `NULL`, no filtering is applied on
  `value_as_concept_id`.

- valueAsNumber:

  A named list defining cohorts based on numeric measurement ranges.
  Each list element should contain one or more numeric vectors of length
  two, specifying the allowed range(s) for the measurement value. If the
  numeric vector is named, the name should correspond to the
  `unit_concept_id` that will be used for that range.

- tableName:

  Character vector specifying which OMOP tables to use. Accepts
  "measurement", "observation", or both. Defaults to `NULL`.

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

  Character vector of length 1 or with one reason per cohort, or a glue
  expression producing those reasons. Glue expressions can contain:
  `{cohort_name}`, `{concept_set}`.

## Value

A `cohort_table` object stored in `cdm` under `name`, containing the
cohort set, attrition, and codelist attributes.

## Examples

``` r
# \donttest{
library(CohortConstructor)
library(omock)
library(dplyr)

cdm <- mockVocabularyTables(concept = tibble(
  concept_id = c(4326744, 4298393, 45770407, 8876, 4124457),
  concept_name = c("Blood pressure", "Systemic blood pressure",
                   "Baseline blood pressure", "millimeter mercury column",
                   "Normal range"),
  domain_id = "Measurement",
  vocabulary_id = c("SNOMED", "SNOMED", "SNOMED", "UCUM", "SNOMED"),
  standard_concept = "S",
  concept_class_id = c("Observable Entity", "Observable Entity",
                       "Observable Entity", "Unit", "Qualifier Value"),
  concept_code = NA_character_,
  valid_start_date = as.Date(NA_character_),
  valid_end_date = as.Date(NA_character_),
  invalid_reason = NA_character_
)) |>
  mockCdmFromTables(tables = list(
    measurement = tibble(
      measurement_id = 1:4L,
      person_id = c(1L, 1L, 2L, 3L),
      measurement_concept_id = c(4326744L, 4298393L, 4298393L, 45770407L),
      measurement_date = as.Date(c("2000-07-01", "2000-12-11", "2002-09-08", "2015-02-19")),
      measurement_type_concept_id = 0L,
      value_as_number = c(100, 125, NA, NA),
      value_as_concept_id = c(0L, 0L, 0L, 4124457L),
      unit_concept_id = c(8876L, 8876L, 0L, 0L)
   )
 ))

# create one cohort of blood pressure measurements indicating normal levels
cdm$cohort <- measurementCohort(
  cdm = cdm,
  name = "cohort",
  conceptSet = list("blood_pressure" = c(4326744, 4298393, 45770407)),
  valueAsConcept = list("normal_blood_preassure" = c(4124457)),
  valueAsNumber = list("normal_blood_preassure" = list("8876" = c(70, 120))),
  useRecordsBeforeObservation = FALSE
)
#> Warning: ! `codelist` cast to integers.
#> ℹ Subsetting table measurement using 3 concepts with domain: measurement.
#> ℹ Combining tables.
#> ℹ Applying measurement requirements.
#> ℹ Getting records in observation.
#> ℹ Creating cohort attributes.
#> ✔ Cohort cohort created.

cdm$cohort
#> # A tibble: 2 × 4
#>   cohort_definition_id subject_id cohort_start_date cohort_end_date
#> *                <int>      <int> <date>            <date>         
#> 1                    1          1 2000-07-01        2000-07-01     
#> 2                    1          3 2015-02-19        2015-02-19     

# create two cohorts of blood preassure measurements, one with results
# indicating normal blood pressure and the other inidcating high

cdm$cohort2 <- measurementCohort(
  cdm = cdm,
  name = "cohort2",
  conceptSet = list("blood_pressure" = c(4326744, 4298393, 45770407)),
  valueAsConcept = list(
    "normal_blood_pressure" = 4124457,
    "high_blood_pressure" = 4328749
  ),
  valueAsNumber = list(
    "normal_blood_pressure" = list("8876" = c(70, 120)),
    "high_blood_pressure" = list("8876" = c(121, 200))
  ),
  useRecordsBeforeObservation = TRUE
)
#> Warning: ! `codelist` cast to integers.
#> ℹ Subsetting table measurement using 3 concepts with domain: measurement.
#> ℹ Combining tables.
#> ℹ Applying measurement requirements.
#> ℹ Getting records in observation.
#> Warning: There were 3 warnings in `dplyr::mutate()`.
#> The first warning was:
#> ℹ In argument: `min_days_start = min(.data$days_start_obs, na.rm = TRUE)`.
#> ℹ In group 1: `cohort_definition_id = 1`, `subject_id = 1`, `cohort_start_date
#>   = 2000-12-11`, `cohort_end_date = 2000-12-11`.
#> Caused by warning in `min()`:
#> ! no non-missing arguments to min; returning Inf
#> ℹ Run `dplyr::last_dplyr_warnings()` to see the 2 remaining warnings.
#> ℹ Creating cohort attributes.
#> ✔ Cohort cohort2 created.

cdm$cohort2 |> settings()
#> # A tibble: 2 × 6
#>   cohort_definition_id cohort_name           cdm_version vocabulary_version
#>                  <int> <chr>                 <chr>       <chr>             
#> 1                    1 high_blood_pressure   5.3         mock              
#> 2                    2 normal_blood_pressure 5.3         mock              
#> # ℹ 2 more variables: measurement_value_as_number <chr>,
#> #   measurement_value_as_concept <chr>

# }
```

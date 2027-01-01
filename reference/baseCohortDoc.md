# Helper for consistent documentation of `conceptCohort`, `measurementCohort`, and `customCohort`.

Helper for consistent documentation of `conceptCohort`,
`measurementCohort`, and `customCohort`.

## Arguments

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

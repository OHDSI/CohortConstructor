# Helper for consistent documentation of `conceptSet`.

Helper for consistent documentation of `conceptSet`.

## Arguments

- conceptSet:

  A `conceptSet`, which can either be a `codelist` or a
  `conceptSetExpression` (validated with
  [`omopgenerics::validateConceptSetArgument()`](https://darwin-eu.github.io/omopgenerics/reference/validateConceptSetArgument.html)).
  Only one entry is allowed in
  [`measurementCohort()`](https://ohdsi.github.io/CohortConstructor/reference/measurementCohort.md).
  If empty,
  [`conceptCohort()`](https://ohdsi.github.io/CohortConstructor/reference/conceptCohort.md)
  and
  [`measurementCohort()`](https://ohdsi.github.io/CohortConstructor/reference/measurementCohort.md)
  return an empty cohort, and
  [`requireConceptIntersect()`](https://ohdsi.github.io/CohortConstructor/reference/requireConceptIntersect.md)
  returns the input cohort.

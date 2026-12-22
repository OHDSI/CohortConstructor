# Function to create a mock cdm reference for CohortConstructor

`mockCohortConstructor()` creates an example dataset that can be used
for demonstrating and testing the package. It builds a mock CDM
reference using the `GiBleed` vocabulary set with 100 individuals,
standard clinical tables (observation period, drug exposure, condition
occurrence, observation, measurement, and death), and two cohort tables:
`cohort1` (filtered to the earliest `cohort_start_date` per `subject_id`
and `cohort_definition_id`) and `cohort2` (containing two cohorts).

## Usage

``` r
mockCohortConstructor(source = "local", seed = 1)
```

## Arguments

- source:

  Source for the mock cdm, either `"local"` (default) or `"duckdb"` to
  insert the CDM reference into an in-memory DuckDB database.

- seed:

  An optional integer used to set the seed for random number generation
  (defaults to `1`), ensuring reproducibility of the generated data. If
  provided, this seed allows the function to produce consistent results
  each time. If `NULL`, the seed is not set, which can lead to different
  outputs on each run.

## Value

A `cdm_reference` object containing the mock clinical and cohort tables,
stored locally or in an in-memory DuckDB database depending on `source`.

## Examples

``` r
# \donttest{
library(CohortConstructor)
cdm <- mockCohortConstructor()
#> ℹ Reading GiBleed tables.

cdm
#> 
#> ── # OMOP CDM reference (local) of mock database ───────────────────────────────
#> • omop tables: cdm_source, concept, concept_ancestor, concept_relationship,
#> concept_synonym, condition_occurrence, death, drug_exposure, drug_strength,
#> measurement, observation, observation_period, person, vocabulary
#> • cohort tables: cohort1, cohort2
#> • achilles tables: -
#> • other tables: -
# }
```

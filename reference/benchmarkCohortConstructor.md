# Run benchmark of CohortConstructor package

Run benchmark of CohortConstructor cohort instantiation time compared to
CIRCE from JSON. More information in the benchmarking vignette.

## Usage

``` r
benchmarkCohortConstructor(
  cdm,
  runCIRCE = TRUE,
  runCohortConstructorDefinition = TRUE,
  runCohortConstructorDomain = TRUE,
  dropCohorts = TRUE
)
```

## Arguments

- cdm:

  A cdm reference.

- runCIRCE:

  A logical indicating whether to run cohorts from JSON definitions
  generated with Atlas. Defaults to `TRUE`. Automatically switched to
  `FALSE` with a warning when `cdm` has a `local_cdm` source.

- runCohortConstructorDefinition:

  A logical indicating whether to run the benchmark part where cohorts
  are created with CohortConstructor by definition (one by one,
  separately). Defaults to `TRUE`.

- runCohortConstructorDomain:

  A logical indicating whether to run the benchmark part where cohorts
  are created with CohortConstructor by domain (instantiating base
  cohorts all together, as a set). Defaults to `TRUE`.

- dropCohorts:

  A logical indicating whether to drop the `benchmark` cohort table
  created during the benchmark. Intermediate tables are always dropped
  regardless of this setting. Defaults to `TRUE`.

## Value

A `<summarised_result>` object combining benchmark execution times,
cohort counts, and OMOP table counts, along with cohort overlap and
timing comparisons when both `runCIRCE` and at least one
CohortConstructor benchmark (`runCohortConstructorDefinition` or
`runCohortConstructorDomain`) are `TRUE`. Intermediate tables created
during the benchmark are always dropped from `cdm`, and the `benchmark`
cohort table is dropped when `dropCohorts` is `TRUE`.

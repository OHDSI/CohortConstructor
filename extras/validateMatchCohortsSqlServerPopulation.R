# Developer validation using synthetic data and installed CRAN packages.
# Run from the repository root:
# Rscript extras/validateMatchCohortsSqlServerPopulation.R
# This does not connect to SQL Server or access a real CDM.
library(dplyr)
source("extras/benchmarkMatchCohortsSqlServer.R")

validateMatchPopulation <- function() {
  ns <- asNamespace("CohortConstructor")
  baseline <- new.env(parent = ns)
  sys.source("extras/matchCohortsSqlServerCandidate.R", envir = baseline)
  candidate <- new.env(parent = baseline)
  sys.source("extras/matchCohortsSqlServerPopulation.R", envir = candidate)
  # Reproduce the SQL Server COUNT_BIG representation and driver alternatives.
  # In the original variant, c(0L, integer64_count) lost its integer64 class.
  stopifnot(requireNamespace("bit64", quietly = TRUE))
  for (convert in list(as.integer, as.double, bit64::as.integer64, as.character)) {
    initial <- tibble(number_records = convert(17649004), number_subjects = 17649004L)
    cases <- tibble(cohort_definition_id = 1L, number_records = convert(1), number_subjects = 1L)
    final <- tibble(cohort_definition_id = 1L, number_records = convert(17649002), number_subjects = 17649002L)
    counts <- candidate$matchPopulationAttrition(initial, initial, cases, final, 1L)
    stopifnot(identical(counts$number_records, c(17649004L, 17649003L, 17649002L)),
              identical(counts$excluded_records, c(0L, 1L, 1L)),
              identical(counts$excluded_subjects, c(0L, 1L, 1L)))
  }
  for (invalid in list(NA_real_, "not a count", -1, 0.5, Inf, 2147483648)) {
    error <- tryCatch({
      candidate$matchPopulationIntegerCounts(tibble(number_records = invalid, number_subjects = 0L))
      FALSE
    }, error = function(e) grepl("Unsupported number_records", conditionMessage(e)))
    stopifnot(error)
  }
  canonical <- function(x) {
    x <- as_tibble(collect(x))
    x |> select(sort(names(x))) |> arrange(across(everything()))
  }
  fixture <- function() {
    person <- tibble(person_id = 1:40L, gender_concept_id = rep(c(8507L, 8532L), 20),
                     year_of_birth = rep(c(1980L, 1980L, 1981L, 1981L), 10),
                     race_concept_id = 0L, ethnicity_concept_id = 0L)
    # Person 1's stratum has only cases; cohort 30 loses all targets when
    # matching birth year. Other population strata are unused by some cohorts.
    person$year_of_birth[c(1, 5)] <- c(1901L, 1902L)
    omopgenerics::cdmFromTables(
      tables = list(person = person, observation_period = tibble(
        observation_period_id = 1:41L, person_id = c(1:40L, 11L),
        observation_period_start_date = as.Date(c(rep("1990-01-01", 40), "2009-01-01")),
        observation_period_end_date = as.Date(c(rep("2021-01-01", 10), "2008-01-01",
                                               rep("2021-01-01", 28), "2001-01-01", "2021-01-01")),
        period_type_concept_id = 44814724L)),
      cohortTables = list(prev_cohorts = tibble(
        cohort_definition_id = c(10L, 10L, 10L, 20L, 20L, 30L, 40L),
        subject_id = c(1L, 1L, 2L, 3L, 4L, 5L, 6L),
        cohort_start_date = as.Date(c("2005-01-01", rep("2010-01-01", 6))),
        cohort_end_date = cohort_start_date + 1L)), cdmName = "test")
  }
  installed <- get("matchCohorts", ns)
  for (backend in c("local", "duckdb", "duckdb_integer64")) {
    con <- NULL
    cdm <- fixture()
    if (backend != "local") {
      con <- DBI::dbConnect(duckdb::duckdb(),
        bigint = if (backend == "duckdb_integer64") "integer64" else "numeric")
      cdm <- omopgenerics::insertCdmTo(cdm,
        CDMConnector::dbSource(con, writeSchema = c(schema = "main", prefix = "test_")))
    }
    input <- canonical(cdm$prev_cohorts)
    for (sex in c(FALSE, TRUE)) for (birth in c(FALSE, TRUE)) {
      cdm$old_target <- CohortConstructor::subsetCohorts(cdm$prev_cohorts, c(10L, 20L, 30L), name = "old_target")
      cdm$new_target <- CohortConstructor::subsetCohorts(cdm$prev_cohorts, c(10L, 20L, 30L), name = "new_target")
      groups <- baseline$getMatchGroupId(sex, birth, cdm, "validation_groups")
      cdm$old_control <- baseline$getNewCohort(cdm$old_target, "old_control", groups)
      cdm$old_control <- baseline$excludeCases(cdm, "old_target", "old_control")
      cdm <- baseline$excludeNoMatchedIndividuals(cdm, "old_target", "old_control", groups)
      cdm <- candidate$prepareMatchPopulation(cdm, "new_target", "new_control", groups)
      stopifnot(
        isTRUE(all.equal(canonical(cdm$old_target), canonical(cdm$new_target))),
        isTRUE(all.equal(canonical(cdm$old_control), canonical(cdm$new_control))),
        isTRUE(all.equal(canonical(omopgenerics::attrition(cdm$old_target)),
                         canonical(omopgenerics::attrition(cdm$new_target)))),
        isTRUE(all.equal(canonical(omopgenerics::attrition(cdm$old_control)),
                         canonical(omopgenerics::attrition(cdm$new_control)))),
        isTRUE(all.equal(canonical(omopgenerics::settings(cdm$old_control)),
                         canonical(omopgenerics::settings(cdm$new_control)))),
        identical(input, canonical(cdm$prev_cohorts))
      )
      message(backend, ": exact population/target/attrition equivalence; sex=", sex, "; birth=", birth)
    }
    if (!is.null(con)) DBI::dbDisconnect(con, shutdown = TRUE)
  }

  # Exercise the actual instrumented runner with CRAN installed, including
  # zero ratio, no matching columns, selected cohorts and original retention.
  con <- DBI::dbConnect(duckdb::duckdb(), bigint = "integer64")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  cdm <- omopgenerics::insertCdmTo(fixture(),
    CDMConnector::dbSource(con, writeSchema = c(schema = "main", prefix = "test_")))
  input <- canonical(cdm$prev_cohorts)
  out <- tempfile("match-population-validation-")
  tablesBefore <- sort(omopgenerics::listSourceTables(cdm))
  preflight <- benchmarkMatchCohortsSqlServer(cdm, variants = "population_first",
    preflightOnly = TRUE, outputDir = out, allowOtherBackend = TRUE)
  stopifnot(preflight$status == "ok", !file.exists(file.path(out, "runs.csv")),
            identical(tablesBefore, sort(omopgenerics::listSourceTables(cdm))))
  runs <- benchmarkMatchCohortsSqlServer(cdm, ratio = 2,
    variants = c("optimized", "population_first"), outputDir = out, allowOtherBackend = TRUE)
  stopifnot(all(runs$status == "ok"))
  for (ratio in c(0, Inf)) {
    runs <- benchmarkMatchCohortsSqlServer(cdm, ratio = ratio, cohortId = 20L,
      matchSex = FALSE, matchYearOfBirth = FALSE, keepOriginalCohorts = TRUE,
      variants = "population_first", outputDir = out, allowOtherBackend = TRUE)
    stopifnot(all(runs$status == "ok"))
  }
  runs <- benchmarkMatchCohortsSqlServer(cdm, cohortId = 30L,
    variants = "population_first", outputDir = out, allowOtherBackend = TRUE)
  stopifnot(all(runs$status == "ok"))
  stopifnot(all(read.csv(file.path(out, "checks.csv"))$violations == 0),
            !any(startsWith(omopgenerics::listSourceTables(cdm), "ccmb_")),
            identical(input, canonical(cdm$prev_cohorts)),
            identical(installed, get("matchCohorts", ns)))
  message("All equivalence and runner checks passed. Reports: ", out)
  invisible(runs)
}

validateMatchPopulation()

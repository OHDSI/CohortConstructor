# Run from the package root, for example:
# Rscript extras/benchmarkMatchCohorts.R --repeats=3 --cases=small,medium,large
# Database creation and data loading are excluded from timings. Each version gets
# an untimed warm-up, and the order is reversed on alternate repetitions.
devtools::load_all(quiet = TRUE)

args <- commandArgs(trailingOnly = TRUE)
argument <- function(name, default) {
  value <- args[startsWith(args, paste0("--", name, "="))]
  if (length(value)) sub(paste0("^--", name, "="), "", value[[1]]) else default
}
repetitions <- as.integer(argument("repeats", "3"))
caseNames <- strsplit(argument("cases", "small,medium,large"), ",")[[1]]
versionNames <- strsplit(argument("versions", "original,current,optimized"), ",")[[1]]
output <- argument("output", "/tmp/matchCohorts-benchmark.csv")
stagesOutput <- sub("\\.csv$", "-stages.csv", output)

versions <- c(original = "69925167", current = "c90a1ee3", optimized = "working tree")
cases <- list(
  small = list(people = 10000L, cohorts = 1L, demographics = TRUE),
  medium = list(people = 100000L, cohorts = 5L, demographics = TRUE),
  large = list(people = 1000000L, cohorts = 5L, demographics = TRUE),
  many = list(people = 100000L, cohorts = 20L, demographics = TRUE),
  unmatched = list(people = 100000L, cohorts = 5L, demographics = FALSE)
)
stopifnot(all(caseNames %in% names(cases)), all(versionNames %in% names(versions)))

loadVersion <- function(version) {
  env <- new.env(parent = asNamespace("CohortConstructor"))
  if (version == "optimized") {
    sys.source("R/matchCohorts.R", envir = env)
  } else {
    code <- system2("git", c("show", paste0(versions[[version]], ":R/matchCohorts.R")), stdout = TRUE)
    stopifnot(is.null(attr(code, "status")))
    eval(parse(text = code), envir = env)
  }
  env$stageTimes <- list()
  for (name in c("getNewCohort", "getMatchGroupId", "excludeCases",
                 "excludeNoMatchedIndividuals", "infiniteMatching",
                 "observationControl", "observationTarget", "checkRatio")) {
    if (!exists(name, envir = env, inherits = FALSE)) next
    env[[name]] <- local({
      fun <- env[[name]]
      label <- name
      function(...) {
        start <- proc.time()[["elapsed"]]
        on.exit(env$stageTimes[[label]] <- proc.time()[["elapsed"]] - start)
        fun(...)
      }
    })
  }
  env
}

makeCdm <- function(case) {
  set.seed(42)
  n <- case$people
  person <- tibble::tibble(
    person_id = seq_len(n),
    gender_concept_id = sample(c(8507L, 8532L), n, replace = TRUE),
    year_of_birth = sample(1920:2000, n, replace = TRUE),
    race_concept_id = 0L,
    ethnicity_concept_id = 0L
  )
  observation <- tibble::tibble(
    observation_period_id = seq_len(n), person_id = seq_len(n),
    observation_period_start_date = as.Date("2000-01-01"),
    observation_period_end_date = as.Date("2025-12-31"),
    period_type_concept_id = 44814724L
  )
  cohorts <- lapply(seq_len(case$cohorts), function(id) {
    tibble::tibble(
      cohort_definition_id = as.integer(id),
      subject_id = sample.int(n, n %/% 20L),
      cohort_start_date = as.Date("2010-01-01") + as.integer(id),
      cohort_end_date = as.Date("2025-12-31")
    )
  }) |> dplyr::bind_rows()
  local <- omopgenerics::cdmFromTables(
    tables = list(person = person, observation_period = observation),
    cohortTables = list(cohort = cohorts), cdmName = "benchmark"
  )
  cat("  Uploading", n, "people to DuckDB\n")
  flush.console()
  con <- DBI::dbConnect(duckdb::duckdb())
  DBI::dbExecute(con, "SET threads = 4")
  cdm <- omopgenerics::insertCdmTo(
    local,
    CDMConnector::dbSource(con, writeSchema = c(schema = "main", prefix = "bench_"))
  )
  list(cdm = cdm, con = con)
}

results <- list()
stages <- list()
for (caseName in caseNames) {
  case <- cases[[caseName]]
  cat("Preparing", caseName, "\n")
  flush.console()
  database <- makeCdm(case)
  cdm <- database$cdm
  implementations <- setNames(lapply(versionNames, loadVersion), versionNames)
  for (iteration in 0:repetitions) {
    order <- if (iteration %% 2L == 0L) versionNames else rev(versionNames)
    for (version in order) {
      gc()
      implementation <- implementations[[version]]
      implementation$stageTimes <- list()
      set.seed(100 + iteration)
      time <- system.time({
        matched <- suppressMessages(implementation$matchCohorts(
          cdm$cohort, name = "matched", ratio = 5,
          matchSex = case$demographics, matchYearOfBirth = case$demographics
        ))
      })[["elapsed"]]
      counts <- omopgenerics::cohortCount(matched)
      stopifnot(sum(counts$number_records) == case$people %/% 20L * case$cohorts * 6L)
      stopifnot(!any(grepl("^og", omopgenerics::listSourceTables(cdm))))
      cdm <- omopgenerics::dropSourceTable(cdm, name = "matched")
      cat(caseName, version, iteration, sprintf("%.3fs", time), "\n")
      flush.console()
      if (iteration == 0L) next
      results[[length(results) + 1L]] <- data.frame(
        case = caseName, people = case$people, cohorts = case$cohorts,
        demographics = case$demographics, version = version,
        revision = versions[[version]], repetition = iteration, seconds = time
      )
      stages[[length(stages) + 1L]] <- data.frame(
        case = caseName, version = version, repetition = iteration,
        stage = names(implementation$stageTimes),
        seconds = unlist(implementation$stageTimes, use.names = FALSE)
      )
      write.csv(dplyr::bind_rows(results), output, row.names = FALSE)
      write.csv(dplyr::bind_rows(stages), stagesOutput, row.names = FALSE)
    }
  }
  DBI::dbDisconnect(database$con, shutdown = TRUE)
}
print(dplyr::bind_rows(results) |>
        dplyr::summarise(seconds = median(.data$seconds), .by = c("case", "version")))
cat("\n", R.version.string, "\n")
for (package in c("duckdb", "CDMConnector", "omopgenerics", "dplyr", "dbplyr")) {
  cat(package, as.character(utils::packageVersion(package)), "\n")
}

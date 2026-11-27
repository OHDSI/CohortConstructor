# Source this file in the R session containing cdm$prev_cohorts. Keep
# matchCohortsSqlServerCandidate.R beside it, plus
# matchCohortsSqlServerPopulation.R for the population_first experiment.
# No devtools, Git checkout, or development CohortConstructor installation is
# needed; CRAN 0.6.3 is supported.
#
# source("extras/benchmarkMatchCohortsSqlServer.R")
# benchmarkMatchCohortsSqlServer(cdm, ratio = 1, outputDir = "matching-profile")
#
# Use your actual matching arguments (ratio, cohortId, matchSex, etc.). The
# default runs CRAN once, then the optimized snapshot once; there is no warm-up
# because each full run can take an hour. For an initial diagnosis alone:
# benchmarkMatchCohortsSqlServer(cdm, variants = "cran", outputDir = "matching-profile")
# Later runs append to that directory, including an optional SQL Server index
# experiment. Index construction is included in its elapsed time:
# benchmarkMatchCohortsSqlServer(cdm, variants = c("optimized", "indexed"),
#                              outputDir = "matching-profile")
# To avoid writing the expanded control population three times, test:
# benchmarkMatchCohortsSqlServer(cdm, variants = "population_first", ratio = 1,
#                              outputDir = "matching-profile")
# This preserves the matching rules and attrition steps. It restricts controls
# to target demographic groups and excludes cases before the large table write.
# Its SQL Server speed must be measured; it is not enabled by default.
# Before another long population-first run, exercise the count types and
# attrition round-trip using two synthetic rows (no clinical table scans):
# benchmarkMatchCohortsSqlServer(cdm, variants = "population_first",
#   preflightOnly = TRUE, outputDir = "matching-population-preflight")
# This check also runs automatically before a full population-first benchmark.
# Retained tables (keepTables = TRUE), or leftovers after restarting R, can be
# removed with cleanupMatchCohortsSqlServerBenchmark(cdm, "matching-profile").
# Set repetitions = 2 to repeat in reverse order and assess cache/load effects.
# A numeric cohortId subset reduces target work, but still scans the full
# eligible population for controls; it is not a proportional-size benchmark.
#
# Report back runs.csv, operations.csv, checks.csv, counts.csv, configuration.csv,
# packages.csv, attrition.csv, warnings.csv (if present), and session-info.txt.
# operations.csv is updated BEFORE each
# operation, so a stalled/interrupted run is useful too. SQL files contain query
# text and database identifiers, but the runner exports no person-level rows.
# Stage/compute/validation timings are nested: do not sum operations.csv.
# Use kind == "run" in runs.csv for end-to-end matching times. Validation of
# results and benchmark-table cleanup are measured separately, outside that time.
# runs.csv also contains SQL Server session CPU/IO deltas when available; these
# include the small cost of reading the counters, but exclude result checks.
# Neither input tables nor source indexes are altered. Only uniquely prefixed
# benchmark tables are written/dropped. No caches are cleared or settings changed.
# Optional live server diagnosis: extras/monitorMatchCohortsSqlServer.sql.

benchmarkMatchCohortsSqlServer <- local({
  sourceFiles <- vapply(sys.frames(), function(frame) {
    if (is.null(frame$ofile)) "" else as.character(frame$ofile)
  }, character(1))
  sourceFiles <- sourceFiles[nzchar(sourceFiles)]
  candidateDefault <- if (length(sourceFiles)) {
    file.path(dirname(normalizePath(tail(sourceFiles, 1))), "matchCohortsSqlServerCandidate.R")
  } else {
    file.path("extras", "matchCohortsSqlServerCandidate.R")
  }

  function(cdm, cohortId = NULL, ratio = 1, matchSex = TRUE,
           matchYearOfBirth = TRUE, keepOriginalCohorts = FALSE,
           .softValidation = FALSE, variants = c("cran", "optimized"),
           repetitions = 1L,
           outputDir = paste0("matchCohorts-sqlserver-", format(Sys.time(), "%Y%m%d-%H%M%S")),
           candidateFile = candidateDefault, keepTables = FALSE,
           checkResults = TRUE, allowOtherBackend = FALSE,
           populationFile = file.path(dirname(candidateFile), "matchCohortsSqlServerPopulation.R"),
           preflightOnly = FALSE) {
    packages <- c("CohortConstructor", "omopgenerics", "CDMConnector", "DBI",
                  "dplyr", "dbplyr", "rlang")
    for (package in packages) {
      if (!requireNamespace(package, quietly = TRUE)) stop("Install ", package, ".")
    }
    stopifnot(length(variants) > 0L, !anyDuplicated(variants),
              all(variants %in% c("cran", "optimized", "indexed", "population_first")),
              length(repetitions) == 1L, is.finite(repetitions),
              repetitions >= 1L, repetitions == as.integer(repetitions))
    stopifnot(is.logical(preflightOnly), length(preflightOnly) == 1L, !is.na(preflightOnly))
    if (preflightOnly && !identical(variants, "population_first")) {
      stop("preflightOnly requires variants = 'population_first'.")
    }
    cohort <- cdm[["prev_cohorts"]]
    if (is.null(cohort)) stop("cdm$prev_cohorts must exist.")
    cohortId <- omopgenerics::validateCohortIdArgument({{ cohortId }}, cohort)
    if (!length(cohortId)) stop("No cohort IDs selected.")
    con <- CDMConnector::cdmCon(cdm)
    server <- tryCatch(DBI::dbGetQuery(con, paste(
      "SELECT @@SPID AS session_id,",
      "CAST(SERVERPROPERTY('ProductVersion') AS varchar(128)) AS product_version,",
      "CAST(SERVERPROPERTY('Edition') AS varchar(128)) AS edition"
    )), error = function(e) NULL)
    if (is.null(server) && !allowOtherBackend) {
      stop("Could not read SQL Server session information. Check the CDM connection.")
    }
    if (is.null(server) && "indexed" %in% variants) stop("indexed requires SQL Server.")
    sessionCounters <- function() {
      if (is.null(server)) return(NULL)
      tryCatch(DBI::dbGetQuery(con, paste(
        "SELECT cpu_time, reads, writes, logical_reads",
        "FROM sys.dm_exec_sessions WHERE session_id = @@SPID"
      )), error = function(e) NULL)
    }
    if (any(variants != "cran") && !file.exists(candidateFile)) {
      stop("Candidate file not found: ", candidateFile)
    }
    if ("population_first" %in% variants && !file.exists(populationFile)) {
      stop("Population-first file not found: ", populationFile)
    }
    dir.create(outputDir, recursive = TRUE, showWarnings = FALSE)
    outputDir <- normalizePath(outputDir, mustWork = TRUE)
    stamp <- format(Sys.time(), "%Y%m%d-%H%M%OS6")
    stamp <- gsub("[^0-9-]", "", stamp)
    capture.output(utils::sessionInfo(), file = file.path(outputDir, "session-info.txt"), append = TRUE)
    appendCsv <- function(data, file) {
      file <- file.path(outputDir, file)
      utils::write.table(data, file, sep = ",", row.names = FALSE,
                         col.names = !file.exists(file), append = file.exists(file),
                         na = "", qmethod = "double")
    }
    loadCsv <- function(file) {
      file <- file.path(outputDir, file)
      if (file.exists(file)) utils::read.csv(file, stringsAsFactors = FALSE) else data.frame()
    }
    appendCsv(data.frame(invocation = stamp, package = packages,
                        version = vapply(packages, function(x) as.character(utils::packageVersion(x)), character(1))),
              "packages.csv")
    if (!is.null(server)) {
      appendCsv(cbind(invocation = stamp, server), "server.csv")
      message("SQL Server session_id = ", server$session_id[[1]],
              "; use this in monitorMatchCohortsSqlServer.sql while R is busy.")
    }
    configuration <- list(cohortId = cohortId, ratio = ratio, matchSex = matchSex,
                          matchYearOfBirth = matchYearOfBirth,
                          keepOriginalCohorts = keepOriginalCohorts,
                          .softValidation = .softValidation, variants = variants,
                          repetitions = repetitions, checkResults = checkResults,
                          preflightOnly = preflightOnly,
                          useIndexes = getOption("CohortConstructor.use_indexes"))
    saveRDS(configuration, file.path(outputDir, paste0("configuration-", stamp, ".rds")))
    appendCsv(data.frame(invocation = stamp, cohort_ids = paste(cohortId, collapse = ";"),
                         ratio = ratio, match_sex = matchSex, match_year_of_birth = matchYearOfBirth,
                         keep_original_cohorts = keepOriginalCohorts, soft_validation = .softValidation,
                         variants = paste(variants, collapse = ";"), repetitions = repetitions),
              "configuration.csv")
    if (any(variants != "cran")) {
      file.copy(candidateFile, file.path(outputDir, paste0("candidate-", stamp, ".R")))
    }
    if ("population_first" %in% variants) {
      file.copy(populationFile, file.path(outputDir, paste0("population-", stamp, ".R")))
      preflight <- tryCatch(.checkMatchPopulationCountTypes(cdm, populationFile),
        error = function(e) data.frame(check = "count_type_roundtrip", status = "error",
                                       error = conditionMessage(e)))
      appendCsv(cbind(invocation = stamp, preflight), "population-preflight.csv")
      if (any(preflight$status != "ok")) {
        stop("Population-first count/attrition preflight failed: ", preflight$error[[1]],
             ". No matching run was started.")
      }
      message("Population-first count/attrition preflight passed.")
      if (preflightOnly) return(invisible(preflight))
    }
    operations <- loadCsv("operations.csv")
    runs <- loadCsv("runs.csv")
    ns <- asNamespace("CohortConstructor")
    mainNames <- c("matchCohorts", "getNewCohort", "getMatchCols", "getMatchGroupId",
                   "addMatchCols", "excludeCases", "excludeNoMatchedIndividuals",
                   "excludeIndividualsWithNoMatch", "addRandPairId", "addClusterId",
                   "clusterId", "infiniteMatching", "observationControl", "observationTarget", "checkRatio")
    installedCode <- unlist(lapply(mainNames, function(name) {
      if (!exists(name, ns, inherits = FALSE)) return(NULL)
      c(paste0("# ", name), paste0(name, " <- ", paste(deparse(get(name, ns)), collapse = "\n")), "")
    }))
    writeLines(installedCode, file.path(outputDir, paste0("installed-", stamp, ".R")))
    inputCounts <- omopgenerics::cohortCount(cohort)
    inputCounts <- inputCounts[inputCounts$cohort_definition_id %in% cohortId, , drop = FALSE]
    appendCsv(cbind(invocation = stamp, inputCounts), "input-counts.csv")

    # Rewrite only calls in private function copies. Neither trace() nor
    # assignInNamespace() is used, and installed package bindings stay intact.
    replacements <- c("dplyr::compute" = ".bench_compute",
                      "omopgenerics::newCohortTable" = ".bench_newCohortTable",
                      "omopgenerics::recordCohortAttrition" = ".bench_attrition",
                      "omopgenerics::bind" = ".bench_bind",
                      "omopgenerics::validateCohortArgument" = ".bench_validate",
                      "omopgenerics::tmpPrefix" = ".bench_prefix",
                      "omopgenerics::uniqueTableName" = ".bench_unique")
    rewrite <- function(expr) {
      if (rlang::is_missing(expr)) return(rlang::missing_arg())
      if (!is.call(expr)) return(expr)
      # Also handle function references, e.g. do.call(omopgenerics::bind, ...).
      if (identical(expr[[1]], as.name("::"))) {
        key <- paste(as.character(expr[[2]]), as.character(expr[[3]]), sep = "::")
        if (key %in% names(replacements)) return(as.name(replacements[[key]]))
      }
      head <- expr[[1]]
      if (is.call(head) && identical(head[[1]], as.name("::"))) {
        key <- paste(as.character(head[[2]]), as.character(head[[3]]), sep = "::")
        if (key %in% names(replacements)) expr[[1]] <- as.name(replacements[[key]])
      }
      for (i in seq_along(expr)[-1]) expr[i] <- list(rewrite(expr[[i]]))
      expr
    }

    for (repetition in seq_len(repetitions)) {
      order <- if (repetition %% 2L == 1L) variants else rev(variants)
      for (variant in order) {
        runOne <- function() {
          runPrefix <- paste0("ccmb_", gsub("[^0-9]", "", format(Sys.time(), "%m%d%H%M%OS6")),
                              "_", Sys.getpid(), "_")
          runId <- paste0(runPrefix, variant, "_", repetition)
          outputName <- paste0(runPrefix, "result")
          sqlDir <- file.path(outputDir, runId)
          dir.create(sqlDir)
          stack <- character()
          prefixNumber <- 0L
          result <- NULL
          runRow <- nrow(runs) + 1L
          runs[runRow, c("run_id", "invocation", "variant", "repetition", "kind", "started_at",
                         "status", "seconds", "checks_seconds", "server_cpu_ms", "server_reads",
                         "server_writes", "server_logical_reads", "error", "output_table")] <<-
            list(runId, stamp, variant, repetition, "run", format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3%z"),
                 "running", NA_real_, NA_real_, NA_real_, NA_real_, NA_real_, NA_real_, "", outputName)
          utils::write.csv(runs, file.path(outputDir, "runs.csv"), row.names = FALSE)
          started <- proc.time()[["elapsed"]]
          status <- "interrupted"
          error <- ""
          on.exit({
            if (is.na(runs$seconds[runRow])) runs$seconds[runRow] <<- proc.time()[["elapsed"]] - started
            runs$status[runRow] <<- status
            runs$error[runRow] <<- error
            utils::write.csv(runs, file.path(outputDir, "runs.csv"), row.names = FALSE)
          }, add = TRUE)

          timed <- function(kind, label, code, sql = NULL) {
            id <- nrow(operations) + 1L
            sqlFile <- ""
            if (!is.null(sql)) {
              sqlFile <- file.path(runId, sprintf("%04d_%s.sql", id, kind))
              writeLines(sql, file.path(outputDir, sqlFile))
            }
            operations[id, c("id", "run_id", "variant", "repetition", "kind", "label", "parent",
                             "started_at", "status", "seconds", "sql_file", "error")] <<-
              list(id, runId, variant, repetition, kind, label, paste(stack, collapse = "/"),
                   format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3%z"), "running", NA_real_, sqlFile, "")
            utils::write.csv(operations, file.path(outputDir, "operations.csv"), row.names = FALSE)
            previous <- stack
            stack <<- c(stack, label)
            message("[", variant, "] ", paste(stack, collapse = " / "))
            flush.console()
            started <- proc.time()[["elapsed"]]
            status <- "interrupted"
            error <- ""
            on.exit({
              stack <<- previous
              operations$status[id] <<- status
              operations$seconds[id] <<- proc.time()[["elapsed"]] - started
              operations$error[id] <<- error
              utils::write.csv(operations, file.path(outputDir, "operations.csv"), row.names = FALSE)
            })
            value <- tryCatch(force(code), error = function(e) {
              status <<- "error"
              error <<- conditionMessage(e)
              stop(e)
            })
            status <- "ok"
            value
          }
          cleanup <- function() {
            owned <- omopgenerics::listSourceTables(cdm)
            owned <- owned[startsWith(owned, runPrefix)]
            if (length(owned)) {
              appendCsv(data.frame(run_id = runId, table_name = owned, retained = keepTables), "tables.csv")
              if (!keepTables) omopgenerics::dropSourceTable(cdm, name = owned)
            }
          }
          on.exit(tryCatch(timed("cleanup", "cleanup", cleanup()), error = function(e) {
            if (status == "ok") status <<- "cleanup_error"
            message("Cleanup failed for ", runPrefix, ": ", conditionMessage(e))
            runs$status[runRow] <<- status
            utils::write.csv(runs, file.path(outputDir, "runs.csv"), row.names = FALSE)
          }), add = TRUE)

          private <- new.env(parent = ns)
          for (name in ls(ns, all.names = TRUE)) {
            fun <- get(name, ns, inherits = FALSE)
            if (is.function(fun) && identical(environment(fun), ns)) assign(name, fun, private)
          }
          if (variant != "cran") sys.source(candidateFile, envir = private)
          if (variant == "population_first") sys.source(populationFile, envir = private)
          for (name in ls(private, all.names = TRUE)) {
            fun <- get(name, private)
            body(fun) <- rewrite(body(fun))
            environment(fun) <- private
            assign(name, fun, private)
          }
          private$.bench_prefix <- function() {
            prefixNumber <<- prefixNumber + 1L
            paste0(runPrefix, "t", prefixNumber, "_")
          }
          private$.bench_unique <- function(prefix = "") {
            if (!startsWith(prefix, runPrefix)) prefix <- paste0(runPrefix, prefix)
            omopgenerics::uniqueTableName(prefix)
          }
          addExperimentalIndex <- function(table) {
            columns <- colnames(table)
            stage <- if (length(stack)) stack[[1]] else ""
            keys <- NULL
            include <- character()
            if (all(c("cohort_definition_id", "group_id", "pair_id", "cluster_id") %in% columns)) {
              keys <- c("cohort_definition_id", "group_id", "pair_id")
              include <- c("cluster_id", "cohort_start_date")
            } else if (stage == "getMatchGroupId") {
              keys <- "subject_id"
              include <- "group_id"
            } else if (stage == "excludeNoMatchedIndividuals") {
              keys <- c("cohort_definition_id", "group_id")
              include <- c("subject_id", "cohort_start_date", "cohort_end_date")
            } else if ("index_date" %in% columns) {
              keys <- "subject_id"
              include <- c("cohort_definition_id", "cluster_id", "index_date")
            } else if (stage == "observationControl") {
              keys <- "cluster_id"
              include <- c("cohort_definition_id", "subject_id", "cohort_start_date", "cohort_end_date")
            }
            if (is.null(keys) || !all(keys %in% columns)) return(invisible(NULL))
            if (!startsWith(omopgenerics::tableName(table), runPrefix)) stop("Index target is not owned by benchmark.")
            include <- setdiff(intersect(include, columns), keys)
            quoteColumns <- function(x) paste(DBI::dbQuoteIdentifier(con, x), collapse = ", ")
            sql <- paste0("CREATE NONCLUSTERED INDEX ", DBI::dbQuoteIdentifier(con, "ccmb_join"),
                          " ON ", dbplyr::remote_table(table), " (", quoteColumns(keys), ")",
                          if (length(include)) paste0(" INCLUDE (", quoteColumns(include), ")") else "", ";")
            timed("index", omopgenerics::tableName(table), DBI::dbExecute(con, sql), sql = sql)
          }
          private$.bench_compute <- function(x, ...) {
            dots <- list(...)
            label <- if (is.null(dots$name)) "unnamed compute" else as.character(dots$name)
            sql <- if (inherits(x, "tbl_sql")) as.character(dbplyr::sql_render(x)) else NULL
            value <- timed("compute", label, do.call(dplyr::compute, c(list(x = x), dots)), sql)
            if (variant == "indexed") addExperimentalIndex(value)
            value
          }
          private$.bench_newCohortTable <- function(...) timed("metadata", "newCohortTable", omopgenerics::newCohortTable(...))
          private$.bench_attrition <- function(...) timed("attrition", "recordCohortAttrition", omopgenerics::recordCohortAttrition(...))
          private$.bench_bind <- function(...) timed("bind", "bind", omopgenerics::bind(...))
          private$.bench_validate <- function(...) timed("validation", "validateCohortArgument", omopgenerics::validateCohortArgument(...))
          stages <- c("subsetCohorts", "getNewCohort", "getMatchGroupId", "excludeCases",
                      "prepareMatchPopulation", "matchPopulationCounts",
                      "excludeNoMatchedIndividuals", "infiniteMatching", "observationControl",
                      "observationTarget", "checkRatio", "addIndex")
          for (name in intersect(stages, ls(private))) {
            private[[name]] <- local({
              fun <- private[[name]]
              label <- name
              function(...) timed("stage", label, fun(...))
            })
          }
          beforeCounters <- sessionCounters()
          started <- proc.time()[["elapsed"]]
          tryCatch(withCallingHandlers({
            result <- private$matchCohorts(
              cohort, cohortId = cohortId, name = outputName, ratio = ratio,
              matchSex = matchSex, matchYearOfBirth = matchYearOfBirth,
              keepOriginalCohorts = keepOriginalCohorts, .softValidation = .softValidation
            )
            runs$seconds[runRow] <<- proc.time()[["elapsed"]] - started
            afterCounters <- sessionCounters()
            if (!is.null(beforeCounters) && !is.null(afterCounters) &&
                nrow(beforeCounters) == 1L && nrow(afterCounters) == 1L) {
              for (counter in c("cpu_time", "reads", "writes", "logical_reads")) {
                column <- if (counter == "cpu_time") "server_cpu_ms" else paste0("server_", counter)
                runs[runRow, column] <<- as.numeric(afterCounters[[counter]]) - as.numeric(beforeCounters[[counter]])
              }
            }
            # Matching is stochastic: counts may differ between runs. Compare
            # invariants rather than requiring identical sampled individuals.
            status <- "ok"
            counts <- omopgenerics::cohortCount(result)
            appendCsv(cbind(run_id = runId, variant = variant, counts), "counts.csv")
            appendCsv(cbind(run_id = runId, omopgenerics::settings(result)), "settings.csv")
            appendCsv(cbind(run_id = runId, omopgenerics::attrition(result)), "attrition.csv")
            if (checkResults) {
              checkStarted <- proc.time()[["elapsed"]]
              checks <- timed("checks", "result invariants", .checkMatchCohortsBenchmark(
                result, cohort, matchSex, matchYearOfBirth, ratio
              ))
              appendCsv(cbind(run_id = runId, variant = variant, checks), "checks.csv")
              runs$checks_seconds[runRow] <<- proc.time()[["elapsed"]] - checkStarted
              if (any(checks$violations > 0)) status <- "check_failed"
            }
          }, warning = function(w) {
            appendCsv(data.frame(run_id = runId, parent = paste(stack, collapse = "/"),
                                 warning = conditionMessage(w)), "warnings.csv")
          }), error = function(e) {
            if (is.na(runs$seconds[runRow])) runs$seconds[runRow] <<- proc.time()[["elapsed"]] - started
            status <<- "error"
            error <<- conditionMessage(e)
            message("Run failed: ", error)
          })
          message(variant, ": ", round(runs$seconds[runRow], 2), " seconds; ", status)
        }
        expectedRow <- nrow(runs) + 1L
        tryCatch(runOne(), error = function(e) {
          if (nrow(runs) < expectedRow) stop(e)
          row <- nrow(runs)
          runs$status[row] <<- "error"
          runs$error[row] <<- conditionMessage(e)
          utils::write.csv(runs, file.path(outputDir, "runs.csv"), row.names = FALSE)
          message("Benchmark setup failed for ", variant, ": ", conditionMessage(e))
        })
      }
    }
    message("Results: ", outputDir)
    invisible(runs)
  }
})

.checkMatchPopulationCountTypes <- function(cdm, populationFile) {
  candidate <- new.env(parent = asNamespace("CohortConstructor"))
  sys.source(populationFile, envir = candidate)
  con <- CDMConnector::cdmCon(cdm)
  # Exercise the driver's actual BIGINT representation, not just an R integer.
  initial <- DBI::dbGetQuery(con, paste(
    "SELECT CAST(17649004 AS BIGINT) AS number_records,",
    "CAST(17649004 AS INT) AS number_subjects"
  ))
  cases <- DBI::dbGetQuery(con, paste(
    "SELECT CAST(1 AS INT) AS cohort_definition_id,",
    "CAST(1 AS BIGINT) AS number_records, CAST(1 AS INT) AS number_subjects"
  ))
  final <- cases
  final$number_records <- 17649002L
  final$number_subjects <- 17649002L
  attrition <- candidate$matchPopulationAttrition(initial, initial, cases, final, 1L)
  countColumns <- c("number_records", "number_subjects", "excluded_records", "excluded_subjects")
  stopifnot(all(vapply(attrition[countColumns], is.integer, logical(1))),
            identical(attrition$excluded_records, c(0L, 1L, 1L)))

  prefix <- omopgenerics::uniqueTableName("ccmb_type_")
  on.exit({
    owned <- omopgenerics::listSourceTables(cdm)
    owned <- owned[startsWith(owned, prefix)]
    if (length(owned)) omopgenerics::dropSourceTable(cdm, name = owned)
  }, add = TRUE)
  name <- paste0(prefix, "_cohort")
  cdm <- omopgenerics::insertTable(cdm, name = name, table = dplyr::tibble(
    cohort_definition_id = 1L, subject_id = 1:2,
    cohort_start_date = as.Date("2000-01-01"), cohort_end_date = as.Date("2000-01-02")
  ))
  probe <- omopgenerics::newCohortTable(cdm[[name]],
    cohortSetRef = dplyr::tibble(cohort_definition_id = 1L, cohort_name = "count_type_check"),
    cohortAttritionRef = attrition, .softValidation = TRUE)
  # This is the same metadata write/read/subtraction path that failed in the
  # reported observationControl stage, executed here on two synthetic rows.
  probe <- omopgenerics::recordCohortAttrition(probe, "Synthetic count type check")
  last <- omopgenerics::attrition(probe) |>
    dplyr::filter(.data$reason_id == 4L)
  stopifnot(nrow(last) == 1L, last$number_records == 2L, last$number_subjects == 2L,
            last$excluded_records == 17649000L, last$excluded_subjects == 17649000L)
  data.frame(check = "count_type_roundtrip", status = "ok", error = "")
}

cleanupMatchCohortsSqlServerBenchmark <- function(cdm, outputDir) {
  runs <- utils::read.csv(file.path(outputDir, "runs.csv"), stringsAsFactors = FALSE)
  outputs <- unique(runs$output_table)
  if (!length(outputs) || anyNA(outputs) ||
      !all(grepl("^ccmb_[0-9]+_[0-9]+_result$", outputs))) {
    stop("The report contains an unrecognised benchmark output name.")
  }
  prefixes <- sub("result$", "", outputs)
  tables <- omopgenerics::listSourceTables(cdm)
  owned <- tables[vapply(tables, function(table) any(startsWith(table, prefixes)), logical(1))]
  if (length(owned)) omopgenerics::dropSourceTable(cdm, name = owned)
  message("Removed ", length(owned), " benchmark tables.")
  invisible(owned)
}

.checkMatchCohortsBenchmark <- function(result, original, matchSex, matchYearOfBirth, ratio) {
  metadata <- attr(result, "cohort_set") |>
    dplyr::select("cohort_definition_id", "target_cohort_id", "match_status")
  records <- result |> dplyr::inner_join(metadata, by = "cohort_definition_id")
  targets <- records |>
    dplyr::filter(.data$match_status == "target") |>
    dplyr::select("cluster_id", "target_cohort_id", "target_subject" = "subject_id",
                  "target_date" = "cohort_start_date")
  controls <- records |> dplyr::filter(.data$match_status == "control")
  nrowSql <- function(x) as.numeric(x |> dplyr::summarise(n = dplyr::n()) |> dplyr::pull("n"))
  answer <- list()
  add <- function(name, query) answer[[name]] <<- nrowSql(query)
  add("duplicate_target_clusters", targets |> dplyr::count(.data$cluster_id) |> dplyr::filter(.data$n != 1))
  add("controls_without_target", controls |> dplyr::anti_join(targets, by = c("cluster_id", "target_cohort_id")))
  pairs <- controls |>
    dplyr::inner_join(targets, by = c("cluster_id", "target_cohort_id"))
  add("incorrect_index_date", pairs |> dplyr::filter(.data$cohort_start_date != .data$target_date))
  add("duplicate_control_subjects", controls |>
        dplyr::count(.data$target_cohort_id, .data$subject_id) |> dplyr::filter(.data$n > 1))
  add("cases_used_as_controls", controls |>
        dplyr::semi_join(original, by = c("target_cohort_id" = "cohort_definition_id", "subject_id")))
  if (ratio >= 1) add("targets_without_controls", targets |> dplyr::anti_join(controls, by = "cluster_id"))
  if (is.finite(ratio)) {
    add("ratio_exceeded", controls |> dplyr::count(.data$cluster_id) |> dplyr::filter(.data$n > .env$ratio))
  }
  cdm <- omopgenerics::cdmReference(result)
  observation <- cdm$observation_period |>
    dplyr::select("subject_id" = "person_id", "observation_period_start_date", "observation_period_end_date")
  inObservation <- controls |>
    dplyr::inner_join(observation, by = "subject_id", relationship = "many-to-many") |>
    dplyr::filter(.data$cohort_start_date >= .data$observation_period_start_date,
                  .data$cohort_start_date <= .data$observation_period_end_date,
                  .data$cohort_end_date == .data$observation_period_end_date) |>
    dplyr::distinct(.data$cohort_definition_id, .data$subject_id, .data$cohort_start_date)
  add("controls_outside_observation", controls |>
        dplyr::anti_join(inObservation, by = c("cohort_definition_id", "subject_id", "cohort_start_date")))
  matchColumns <- c("gender_concept_id"[matchSex], "year_of_birth"[matchYearOfBirth])
  if (length(matchColumns)) {
    person <- cdm$person |> dplyr::select("person_id", dplyr::all_of(matchColumns))
    compatible <- pairs |>
      dplyr::inner_join(person, by = c("subject_id" = "person_id")) |>
      dplyr::inner_join(person, by = c("target_subject" = "person_id", stats::setNames(matchColumns, matchColumns))) |>
      dplyr::distinct(.data$cohort_definition_id, .data$subject_id, .data$cohort_start_date)
    add("demographic_mismatch", controls |>
          dplyr::anti_join(compatible, by = c("cohort_definition_id", "subject_id", "cohort_start_date")))
  }
  data.frame(check = names(answer), violations = as.numeric(unlist(answer, use.names = FALSE)))
}

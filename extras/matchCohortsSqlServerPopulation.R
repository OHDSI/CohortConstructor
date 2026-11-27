# Experimental population-first variant. The runner loads the unchanged
# optimized snapshot first, then this overlay into its private environment.
# Matching, observation checks and ratio sampling use the same implementations.
# Only control preparation changes; no source tables or installed functions change.
# Keep this file and matchCohortsSqlServerCandidate.R beside the runner.

matchCohorts <- function(cohort,
                         cohortId = NULL,
                         matchSex = TRUE,
                         matchYearOfBirth = TRUE,
                         ratio = 1,
                         keepOriginalCohorts = FALSE,
                         name = tableName(cohort),
                         .softValidation = FALSE) {
  cli::cli_inform("Starting matching")

  # validate initial input
  name <- omopgenerics::validateNameArgument(name, validation = "warning")
  cohort <- omopgenerics::validateCohortArgument(cohort)
  cdm <- omopgenerics::validateCdmArgument(omopgenerics::cdmReference(cohort))
  cohortId <- omopgenerics::validateCohortIdArgument({{cohortId}}, cohort, validation = "warning")
  omopgenerics::assertNumeric(ratio, min = 0, length = 1)
  omopgenerics::assertLogical(matchSex, length = 1)
  omopgenerics::assertLogical(matchYearOfBirth, length = 1)
  omopgenerics::assertLogical(.softValidation)

  if (length(cohortId) == 0) {
    cli::cli_warn("Returning empty cohort as `cohortId` is not valid.")
    cdm <- omopgenerics::emptyCohortTable(cdm = cdm, name = name)
    return(cdm[[name]])
  }

  # table prefix
  tablePrefix <- omopgenerics::tmpPrefix()
  target <- omopgenerics::uniqueTableName(tablePrefix)
  control <- omopgenerics::uniqueTableName(tablePrefix)
  matchIds <- omopgenerics::uniqueTableName(tablePrefix)

  if (keepOriginalCohorts) {
    keep <- omopgenerics::uniqueTableName(tablePrefix)
    cdm[[keep]] <- subsetCohorts(cohort, cohortId, name = keep)
  }

  if (cohort |> settings() |> nrow() == 0) {
    cdm[[name]] <- cohort |>
      dplyr::relocate(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
      dplyr::compute(name = name, temporary = FALSE,
                     logPrefix = "CohortConstructor_matchCohorts_relocate_") |>
      omopgenerics::newCohortTable(.softValidation = TRUE)
    return(cdm[[name]])
  }

  # create target cohort
  cli::cli_inform(c("i" = "Creating copy of target cohort."))
  cdm[[target]] <- subsetCohorts(
    cohort = cohort,
    cohortId = cohortId,
    name = target
  )

  # get target cohort id
  cli::cli_inform(c("*" = "{length(cohortId)} cohort{?s} to be matched."))

  # get matched tables
  groupId <- getMatchGroupId(matchSex, matchYearOfBirth, cdm, matchIds)

  # Build only controls in target strata, excluding cases before materialising
  # the expanded table. This also records the original three attrition steps.
  cli::cli_inform(c("i" = "Preparing eligible control population."))
  cdm <- prepareMatchPopulation(cdm, target, control, groupId)

  # Match as ratio was infinite
  cdm <- infiniteMatching(cdm, target, control)

  # Delete controls that are not in observation
  cli::cli_inform(c("*" = "Removing controls that were not in observation at index date"))
  cdm[[control]] <- observationControl(cdm[[control]])
  cli::cli_inform(c("*" = "Excluding target records whose pair is not in observation"))
  cdm[[target]] <- observationTarget(cdm, target, control)

  # Check ratio
  cli::cli_inform(c("*" = "Adjusting ratio"))
  cdm[[control]] <- checkRatio(cdm[[control]], ratio)

  # update settings
  cdm[[control]] <- cdm[[control]] |>
    dplyr::relocate(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
    omopgenerics::newCohortTable(
      cohortSetRef = settings(cdm[[control]]) |>
        dplyr::select("cohort_definition_id", "cohort_name") |>
        dplyr::mutate(
          "target_table_name" = omopgenerics::tableName(cohort),
          "target_cohort_id" = .data$cohort_definition_id,
          "match_sex" = .env$matchSex,
          "match_year_of_birth" = .env$matchYearOfBirth,
          "match_status" = "control"
        ) |>
        dplyr::left_join(
          settings(cdm[[target]]) |>
            dplyr::mutate(
              "cohort_name" = paste0(.data$cohort_name, "_sampled")) |>
            dplyr::select("cohort_definition_id", "target_cohort_name" = "cohort_name"),
          by = "cohort_definition_id"
        ) |>
        dplyr::select(
          "cohort_definition_id",
          "cohort_name",
          "target_table_name",
          "target_cohort_id",
          "target_cohort_name",
          "match_sex",
          "match_year_of_birth",
          "match_status"
        )
      ,
      .softValidation = .softValidation
    )
  cdm[[target]] <- cdm[[target]] |>
    dplyr::relocate(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
    omopgenerics::newCohortTable(
      cohortSetRef = settings(cdm[[target]]) |>
        dplyr::select("cohort_definition_id", "cohort_name") |>
        dplyr::mutate(
          "cohort_name" = paste0(.data$cohort_name, "_sampled")) |>
        dplyr::mutate(
          "target_table_name" = omopgenerics::tableName(cohort),
          "target_cohort_id" = .data$cohort_definition_id,
          "target_cohort_name" = .data$cohort_name,
          "match_sex" = .env$matchSex,
          "match_year_of_birth" = .env$matchYearOfBirth,
          "match_status" = "target"
        )
      ,
      .softValidation = .softValidation
    )

  # Bind both cohorts
  cli::cli_inform(c("Binding cohorts"))
  cohorts <- list(cdm[[target]], cdm[[control]])
  if (keepOriginalCohorts) cohorts <- c(list(cdm[[keep]]), cohorts)
  cdm <- do.call(omopgenerics::bind, c(cohorts, "name" = name))

  # drop tmp tables
  omopgenerics::dropSourceTable(cdm = cdm, name = dplyr::starts_with(tablePrefix))

  useIndexes <- getOption("CohortConstructor.use_indexes")
  if (!isFALSE(useIndexes)) {
    addIndex(
      cohort = cdm[[name]],
      cols = c("subject_id", "cohort_start_date")
    )
  }

  # Return
  cli::cli_inform(c("v" = "Done"))
  return(cdm[[name]])
}

prepareMatchPopulation <- function(cdm, target, control, groupId) {
  firstName <- omopgenerics::uniqueTableName()
  populationName <- omopgenerics::uniqueTableName()
  targetGroupsName <- omopgenerics::uniqueTableName()
  cohortSet <- settings(cdm[[target]]) |>
    dplyr::select("cohort_definition_id", "cohort_name") |>
    dplyr::mutate(cohort_name = paste0(.data$cohort_name, "_matched"))

  # Keep precisely the original first-observation rule, including ties. Do not
  # restrict observation dates here: assignment to target dates is still random.
  first <- cdm$observation_period |>
    dplyr::select(
      subject_id = "person_id",
      cohort_start_date = "observation_period_start_date",
      cohort_end_date = "observation_period_end_date"
    ) |>
    dplyr::group_by(.data$subject_id) |>
    dplyr::filter(.data$cohort_start_date == min(.data$cohort_start_date, na.rm = TRUE)) |>
    dplyr::ungroup() |>
    dplyr::compute(name = firstName)
  initial <- matchPopulationCounts(first)

  if (is.null(groupId)) {
    population <- first |> dplyr::mutate(group_id = 1L)
    targets <- cdm[[target]] |> dplyr::mutate(group_id = 1L)
  } else {
    population <- first |> dplyr::inner_join(groupId, by = "subject_id")
    targets <- cdm[[target]] |> dplyr::inner_join(groupId, by = "subject_id")
  }
  population <- population |> dplyr::compute(name = populationName)
  populationCounts <- matchPopulationCounts(population)
  targetGroups <- targets |>
    dplyr::distinct(.data$cohort_definition_id, .data$group_id) |>
    dplyr::compute(name = targetGroupsName)

  # Counts before stratum restriction can be calculated on the unexpanded
  # population: subtract each cohort's observed cases from its population total.
  # Distinct cases prevent multiple target entries from multiplying these counts.
  cases <- population |>
    dplyr::inner_join(
      cdm[[target]] |> dplyr::distinct(.data$cohort_definition_id, .data$subject_id),
      by = "subject_id", relationship = "many-to-many"
    ) |>
    dplyr::group_by(.data$cohort_definition_id) |>
    dplyr::summarise(
      number_records = dplyr::n(), number_subjects = dplyr::n_distinct(.data$subject_id),
      .groups = "drop"
    ) |>
    dplyr::collect()

  # Expand only cohort/group combinations present in the targets. The anti-join
  # applies before the single large write, rather than writing all controls and
  # then rewriting them for each exclusion step.
  controls <- population |>
    dplyr::inner_join(targetGroups, by = "group_id", relationship = "many-to-many") |>
    dplyr::anti_join(cdm[[target]], by = c("cohort_definition_id", "subject_id")) |>
    dplyr::relocate(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
    dplyr::compute(name = control)
  finalCounts <- controls |>
    dplyr::group_by(.data$cohort_definition_id) |>
    dplyr::summarise(
      number_records = dplyr::n(), number_subjects = dplyr::n_distinct(.data$subject_id),
      .groups = "drop"
    ) |>
    dplyr::collect()

  # Preserve all three attrition steps without writing intermediate controls.
  attrition <- matchPopulationAttrition(
    initial, populationCounts, cases, finalCounts, cohortSet$cohort_definition_id
  )
  cdm[[control]] <- controls |>
    omopgenerics::newCohortTable(
      cohortSetRef = cohortSet, cohortAttritionRef = attrition,
      cohortCodelistRef = NULL, .softValidation = TRUE
    )

  # A cohort/group may contain only cases, leaving no eligible controls. Apply
  # the same target exclusion as the optimized baseline in that situation.
  cdm[[target]] <- targets |>
    dplyr::inner_join(
      cdm[[control]] |> dplyr::distinct(.data$cohort_definition_id, .data$group_id),
      by = c("cohort_definition_id", "group_id")
    ) |>
    dplyr::compute(name = target) |>
    omopgenerics::recordCohortAttrition("Exclude individuals that do not have any match")
  cdm <- omopgenerics::dropSourceTable(cdm, c(firstName, populationName, targetGroupsName))
  cdm
}

matchPopulationCounts <- function(x) {
  x |>
    dplyr::summarise(
      number_records = dplyr::n(), number_subjects = dplyr::n_distinct(.data$subject_id)
    ) |>
    dplyr::collect() |>
    matchPopulationIntegerCounts()
}

# COUNT_BIG results can be integer64 (or character with some drivers). Coerce
# before subtraction or concatenation: mixing integer64 and ordinary integers
# with c() can discard the integer64 class and silently corrupt the counts.
# Cohort attrition uses R integers, matching omopgenerics::numberRecords().
matchPopulationIntegerCounts <- function(x) {
  for (column in c("number_records", "number_subjects")) {
    values <- suppressWarnings(as.numeric(x[[column]]))
    if (anyNA(values) || any(!is.finite(values)) ||
        any(values < 0 | values > .Machine$integer.max | values != floor(values))) {
      stop("Unsupported ", column, ": cohort attrition requires non-negative counts up to ",
           .Machine$integer.max, ".", call. = FALSE)
    }
    x[[column]] <- as.integer(values)
  }
  x
}

matchPopulationAttrition <- function(initial, populationCounts, cases, finalCounts, ids) {
  initial <- matchPopulationIntegerCounts(initial)
  populationCounts <- matchPopulationIntegerCounts(populationCounts)
  cases <- matchPopulationIntegerCounts(cases)
  finalCounts <- matchPopulationIntegerCounts(finalCounts)
  caseRecords <- cases$number_records[match(ids, cases$cohort_definition_id)]
  caseSubjects <- cases$number_subjects[match(ids, cases$cohort_definition_id)]
  finalRecords <- finalCounts$number_records[match(ids, finalCounts$cohort_definition_id)]
  finalSubjects <- finalCounts$number_subjects[match(ids, finalCounts$cohort_definition_id)]
  caseRecords[is.na(caseRecords)] <- 0L
  caseSubjects[is.na(caseSubjects)] <- 0L
  finalRecords[is.na(finalRecords)] <- 0L
  finalSubjects[is.na(finalSubjects)] <- 0L
  afterCasesRecords <- populationCounts$number_records - caseRecords
  afterCasesSubjects <- populationCounts$number_subjects - caseSubjects
  dplyr::tibble(
    cohort_definition_id = rep(ids, 3),
    number_records = c(rep(initial$number_records, length(ids)), afterCasesRecords, finalRecords),
    number_subjects = c(rep(initial$number_subjects, length(ids)), afterCasesSubjects, finalSubjects),
    reason_id = rep(1:3, each = length(ids)),
    reason = rep(c("First observation per person", "Exclude cases from controls",
                   "Exclude individuals that do not have any match"), each = length(ids)),
    excluded_records = c(rep(0L, length(ids)), initial$number_records - afterCasesRecords,
                         afterCasesRecords - finalRecords),
    excluded_subjects = c(rep(0L, length(ids)), initial$number_subjects - afterCasesSubjects,
                          afterCasesSubjects - finalSubjects)
  )
}

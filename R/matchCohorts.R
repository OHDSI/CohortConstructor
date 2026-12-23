#' Generate a new age and sex matched cohort
#'
#' @description
#' `matchCohorts()` generates a new cohort matched to individuals in an
#' existing cohort. Individuals are matched based on year of birth and sex.
#' Matching is done at the record level, so if individuals have multiple
#' cohort entries they can be matched to different individuals for each of
#' their records. Two new cohorts are created for each match: the first
#' contains those cohort entries which were matched (`_sampled` is appended to
#' the cohort name), and the other contains the matches found from the
#' database population or `targetCohortTable` (`_matched` is appended to the
#' cohort name). When `targetCohortTable` is supplied, a pair of cohorts is
#' created for each combination of input cohort and target cohort, named
#' `<index_cohort_name>_<target_cohort_name>_sampled` and
#' `<index_cohort_name>_<target_cohort_name>_matched`.
#'
#' @details
#' For each input cohort, `matchCohorts()` removes cases from the eligible
#' control pool (either the database population or each selected cohort in
#' `targetCohortTable`), randomly pairs eligible controls with input cohort
#' records sharing the same matching characteristics (sex and year of birth),
#' keeps only controls who are in observation (or actively in
#' `targetCohortTable`) on their paired record's start date, and caps the number
#' of controls per record at `ratio`. Input cohort records with no eligible
#' control are excluded.
#'
#' To speed up matching when multiple cohorts are processed together, the same
#' random ordering of the control pool is reused across all input cohorts in
#' the call. This means the same individuals are more likely to be selected as
#' controls across different cohorts. Each matched cohort is still a valid
#' random sample on its own, but if you need completely independent control
#' groups across cohorts, run `matchCohorts()` separately for each `cohortId`.
#'
#' @inheritParams cohortDoc
#' @inheritParams cohortIdSubsetDoc
#' @param targetCohortTable Name of a cohort table in the cdm to draw controls
#' from. If `NULL`, controls are drawn from the database population.
#' @param targetCohortId Cohort IDs or names in `targetCohortTable` to match
#' against. If `NULL`, all cohorts in `targetCohortTable` are used.
#' @param ratio Single non-negative numeric value specifying the number of
#'   allowed matches per record in the input cohort. Set to `Inf` to use all
#'   available matches.
#' @inheritParams keepOriginalCohortsDoc
#' @inheritParams nameDoc
#' @inheritParams softValidationDoc
#'
#' @return A `cohort_table` object containing the sampled and matched cohorts
#'   (and the original cohorts if `keepOriginalCohorts = TRUE`). Its
#'   settings include `index_cohort_name`, `target_cohort_name` (`"None
#'   (database population)"` when `targetCohortTable` is `NULL`), and
#'   `match_status` (`"sampled"` or `"matched"`). Returns an empty
#'   cohort table with a warning if `cohortId` is empty or
#'   `targetCohortTable` has no valid cohorts.
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' library(dplyr)
#' cdm <- mockCohortConstructor()
#' cdm$new_matched_cohort <- cdm$cohort2 |>
#'   matchCohorts(
#'     name = "new_matched_cohort",
#'     cohortId = 2,
#'     ratio = 1)
#' cdm$new_matched_cohort
#' }
matchCohorts <- function(cohort,
                         cohortId = NULL,
                         targetCohortTable = NULL,
                         targetCohortId = NULL,
                         ratio = 1,
                         keepOriginalCohorts = FALSE,
                         name = tableName(cohort),
                         .softValidation = FALSE) {

  cli::cli_inform("Starting matching")

  name <- validateNameArgumentInternal(missing(name), name, tableName(cohort))
  cohort <- omopgenerics::validateCohortArgument(cohort)
  cdm <- omopgenerics::validateCdmArgument(omopgenerics::cdmReference(cohort))
  cohortId <- omopgenerics::validateCohortIdArgument({{cohortId}}, cohort, validation = "warning")
  omopgenerics::assertNumeric(ratio, min = 0, length = 1)
  omopgenerics::assertLogical(.softValidation)

  useTargetCohort <- !is.null(targetCohortTable)
  if (useTargetCohort) {
    omopgenerics::assertCharacter(targetCohortTable, length = 1)
    if (!targetCohortTable %in% names(cdm)) {
      cli::cli_abort("`targetCohortTable` ({.val {targetCohortTable}}) not found in `cdm`.")
    }
    targetPoolTable <- omopgenerics::validateCohortArgument(cdm[[targetCohortTable]])
    targetCohortId <- omopgenerics::validateCohortIdArgument(
      {{targetCohortId}},
      targetPoolTable,
      validation = "error"
    )
  } else if (!is.null(substitute(targetCohortId))) {
    cli::cli_warn("`targetCohortId` is ignored when `targetCohortTable` is NULL.")
  }

  if (length(cohortId) == 0) {
    cli::cli_warn("Returning empty cohort as `cohortId` is not valid.")
    cdm <- omopgenerics::emptyCohortTable(cdm = cdm, name = name)
    return(cdm[[name]])
  }

  if (useTargetCohort && length(targetCohortId) == 0) {
    cli::cli_warn("Returning empty cohort as `targetCohortTable` has no cohorts.")
    cdm <- omopgenerics::emptyCohortTable(cdm = cdm, name = name)
    return(cdm[[name]])
  }

  tablePrefix <- omopgenerics::tmpPrefix()
  target <- omopgenerics::uniqueTableName(tablePrefix)
  control <- omopgenerics::uniqueTableName(tablePrefix)

  if (keepOriginalCohorts) {
    keep <- omopgenerics::uniqueTableName(tablePrefix)
    cdm[[keep]] <- subsetCohorts(cohort, cohortId, name = keep)
  }

  if (cohort |> settings() |> nrow() == 0) {
    cdm[[name]] <- cohort |>
      dplyr::relocate(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
      dplyr::compute(
        name = name,
        temporary = FALSE,
        logPrefix = "CohortConstructor_matchCohorts_relocate_"
      ) |>
      omopgenerics::newCohortTable(.softValidation = TRUE)
    return(cdm[[name]])
  }

  cli::cli_inform(c("i" = "Creating copy of target cohort."))
  cdm[[target]] <- subsetCohorts(
    cohort = cohort,
    cohortId = cohortId,
    name = target
  )

  originalSettings <- settings(cdm[[target]]) |>
    dplyr::select(
      "index_cohort_id" = "cohort_definition_id",
      "index_cohort_name" = "cohort_name"
    )

  if (useTargetCohort) {
    targetPoolSettings <- settings(targetPoolTable) |>
      dplyr::filter(.data$cohort_definition_id %in% .env$targetCohortId) |>
      dplyr::select(
        "target_cohort_id" = "cohort_definition_id",
        "target_cohort_name" = "cohort_name"
      )

    pairMap <- dplyr::cross_join(originalSettings, targetPoolSettings) |>
      dplyr::arrange(.data$index_cohort_id, .data$target_cohort_id) |>
      dplyr::mutate(
        "pair_cohort_id" = as.integer(dplyr::row_number()),
        "sampled_name" = paste0(.data$index_cohort_name, "_", .data$target_cohort_name, "_sampled"),
        "matched_name" = paste0(.data$index_cohort_name, "_", .data$target_cohort_name, "_matched")
      )

    pairMapName <- omopgenerics::uniqueTableName(tablePrefix)
    cdm <- omopgenerics::insertTable(
      cdm = cdm,
      name = pairMapName,
      table = pairMap |>
        dplyr::select("index_cohort_id", "target_cohort_id", "pair_cohort_id")
    )

    targetAttrition <- attrition(cdm[[target]]) |>
      dplyr::inner_join(
        pairMap |> dplyr::select("index_cohort_id", "pair_cohort_id"),
        by = c("cohort_definition_id" = "index_cohort_id"),
        relationship = "many-to-many"
      ) |>
      dplyr::mutate("cohort_definition_id" = .data$pair_cohort_id) |>
      dplyr::select(-"pair_cohort_id") |>
      dplyr::arrange(.data$cohort_definition_id, .data$reason_id)

    targetCodelist <- attr(cdm[[target]], "cohort_codelist")
    if (!is.null(targetCodelist)) {
      targetCodelist <- targetCodelist |>
        dplyr::collect() |>
        dplyr::inner_join(
          pairMap |> dplyr::select("index_cohort_id", "pair_cohort_id"),
          by = c("cohort_definition_id" = "index_cohort_id"),
          relationship = "many-to-many"
        ) |>
        dplyr::mutate("cohort_definition_id" = .data$pair_cohort_id) |>
        dplyr::select(-"pair_cohort_id")
    }

    cdm[[target]] <- cdm[[target]] |>
      dplyr::inner_join(
        cdm[[pairMapName]],
        by = c("cohort_definition_id" = "index_cohort_id")
      ) |>
      dplyr::mutate("cohort_definition_id" = .data$pair_cohort_id) |>
      dplyr::select(-"pair_cohort_id") |>
      dplyr::relocate(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
      dplyr::compute(
        name = target,
        temporary = FALSE,
        logPrefix = "CohortConstructor_matchCohorts_expandTarget_"
      ) |>
      omopgenerics::newCohortTable(
        cohortSetRef = pairMap |>
          dplyr::select("cohort_definition_id" = "pair_cohort_id", "cohort_name" = "sampled_name"),
        cohortAttritionRef = targetAttrition,
        cohortCodelistRef = targetCodelist,
        .softValidation = TRUE
      )

    cdm <- omopgenerics::dropSourceTable(cdm = cdm, name = pairMapName)
  } else {
    pairMap <- originalSettings |>
      dplyr::arrange(.data$index_cohort_id) |>
      dplyr::mutate(
        "target_cohort_id" = 1L,
        "target_cohort_name" = NA_character_,
        "pair_cohort_id" = as.integer(.data$index_cohort_id),
        "sampled_name" = paste0(.data$index_cohort_name, "_sampled"),
        "matched_name" = paste0(.data$index_cohort_name, "_matched")
      )

    cdm[[target]] <- cdm[[target]] |>
      dplyr::mutate("target_cohort_id" = 1L)
  }

  cli::cli_inform(c("*" = "{nrow(pairMap)} cohort{?s} to be matched."))
  groupRes <- getMatchGroupId(
    cdm = cdm,
    target = target,
    tablePrefix = tablePrefix
  )
  cdm <- groupRes$cdm

  cli::cli_inform(c("i" = "Preparing population and cohort to match"))
  prep <- preparePopulationAndTarget(
    cdm = cdm,
    target = target,
    groupId = groupRes$groupId,
    groupMapName = groupRes$groupMapName,
    pairMap = pairMap,
    targetCohortTable = targetCohortTable,
    targetCohortId = targetCohortId,
    tablePrefix = tablePrefix
  )
  cdm <- prep$cdm

  cli::cli_inform(c("*" = "Matching target and control per cohort"))
  ratioAppliedInLoop <- !is.infinite(ratio) && ratio >= 1
  cdm <- matchControlsByCohort(
    cdm = cdm,
    target = target,
    control = control,
    oneCohortName = prep$oneCohortName,
    activeCohortIds = prep$activeCohortIds,
    controlAttrition = prep$controlAttrition,
    pairMap = pairMap,
    targetCohortTable = targetCohortTable,
    ratio = ratio,
    applyRatioInLoop = ratioAppliedInLoop,
    tablePrefix = tablePrefix
  )

  cli::cli_inform(c("*" = "Excluding target records whose pair is not in observation"))
  cdm[[target]] <- observationTarget(
    cdm = cdm,
    target = target,
    control = control,
    pairMap = pairMap,
    targetCohortTable = targetCohortTable
  )

  if (!ratioAppliedInLoop && !is.infinite(ratio)) {
    cli::cli_inform(c("*" = "Adjusting ratio"))
    cdm[[control]] <- checkRatio(cdm[[control]], ratio)
  }

  if (useTargetCohort) {
    controlSetRef <- pairMap |>
      dplyr::transmute(
        "cohort_definition_id" = .data$pair_cohort_id,
        "cohort_name" = .data$matched_name,
        "index_cohort_name" = .data$index_cohort_name,
        "target_cohort_name" = .data$target_cohort_name,
        "match_status" = "matched"
      )
    targetSetRef <- pairMap |>
      dplyr::transmute(
        "cohort_definition_id" = .data$pair_cohort_id,
        "cohort_name" = .data$sampled_name,
        "index_cohort_name" = .data$index_cohort_name,
        "target_cohort_name" = .data$target_cohort_name,
        "match_status" = "sampled"
      )
  } else {
    controlSetRef <- pairMap |>
      dplyr::transmute(
        "cohort_definition_id" = .data$pair_cohort_id,
        "cohort_name" = .data$matched_name,
        "index_cohort_name" = .data$index_cohort_name,
        "target_cohort_name" = "None (database population)",
        "match_status" = "matched"
      )
    targetSetRef <- pairMap |>
      dplyr::transmute(
        "cohort_definition_id" = .data$pair_cohort_id,
        "cohort_name" = .data$sampled_name,
        "index_cohort_name" = .data$index_cohort_name,
        "target_cohort_name" = "None (database population)",
        "match_status" = "sampled"
      )
  }

  cdm[[control]] <- cdm[[control]] |>
    dplyr::select(-dplyr::any_of("orig_pair_id")) |>
    dplyr::relocate(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
    omopgenerics::newCohortTable(
      cohortSetRef = controlSetRef,
      .softValidation = .softValidation
    )
  cdm[[target]] <- cdm[[target]] |>
    dplyr::relocate(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
    omopgenerics::newCohortTable(
      cohortSetRef = targetSetRef,
      .softValidation = .softValidation
    )

  cli::cli_inform(c("Binding cohorts"))
  cohorts <- list(cdm[[target]], cdm[[control]])
  if (keepOriginalCohorts) cohorts <- c(list(cdm[[keep]]), cohorts)
  cdm <- do.call(omopgenerics::bind, c(cohorts, "name" = name))

  omopgenerics::dropSourceTable(cdm = cdm, name = dplyr::starts_with(tablePrefix))

  useIndexes <- getOption("CohortConstructor.use_indexes")
  if (!isFALSE(useIndexes)) {
    addIndex(
      cohort = cdm[[name]],
      cols = c("subject_id", "cohort_start_date")
    )
  }

  cli::cli_inform(c("v" = "Done"))
  return(cdm[[name]])
}

getMatchGroupId <- function(cdm, target, tablePrefix) {
  matchCols <- c("gender_concept_id", "year_of_birth")

  groupMap <- cdm[[target]] |>
    dplyr::select("subject_id") |>
    dplyr::distinct() |>
    dplyr::inner_join(
      cdm$person |>
        dplyr::select("subject_id" = "person_id", dplyr::all_of(matchCols)),
      by = "subject_id"
    ) |>
    dplyr::select(dplyr::all_of(matchCols)) |>
    dplyr::distinct() |>
    dplyr::collect() |>
    dplyr::filter(dplyr::if_all(dplyr::all_of(matchCols), ~ !is.na(.x))) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(matchCols))) |>
    dplyr::mutate("group_id" = as.integer(dplyr::row_number()))

  if (nrow(groupMap) == 0) {
    groupId <- cdm$person |>
      dplyr::filter(FALSE) |>
      dplyr::transmute(
        "subject_id" = .data$person_id,
        "group_id" = 1L
      )
    return(list(cdm = cdm, groupId = groupId, groupMapName = NULL))
  }

  groupMapName <- omopgenerics::uniqueTableName(tablePrefix)
  cdm <- omopgenerics::insertTable(
    cdm = cdm,
    name = groupMapName,
    table = groupMap
  )

  groupId <- cdm$person |>
    dplyr::select("subject_id" = "person_id", dplyr::all_of(matchCols)) |>
    dplyr::inner_join(cdm[[groupMapName]], by = matchCols) |>
    dplyr::select("subject_id", "group_id")

  list(cdm = cdm, groupId = groupId, groupMapName = groupMapName)
}

preparePopulationAndTarget <- function(cdm,
                                       target,
                                       groupId,
                                       groupMapName,
                                       pairMap,
                                       targetCohortTable,
                                       targetCohortId,
                                       tablePrefix) {
  oneCohortName <- omopgenerics::uniqueTableName(tablePrefix)
  validPairsName <- omopgenerics::uniqueTableName(tablePrefix)
  matchCols <- c("gender_concept_id", "year_of_birth")
  useTargetCohort <- !is.null(targetCohortTable)

  if (useTargetCohort) {
    distinctPool <- cdm[[targetCohortTable]] |>
      dplyr::filter(.data$cohort_definition_id %in% .env$targetCohortId) |>
      dplyr::select("target_cohort_id" = "cohort_definition_id", "subject_id") |>
      dplyr::distinct()
  } else {
    distinctPool <- cdm[["observation_period"]] |>
      dplyr::select("subject_id" = "person_id") |>
      dplyr::distinct() |>
      dplyr::mutate("target_cohort_id" = 1L)
  }

  validPerson <- cdm$person |>
    dplyr::filter(dplyr::if_all(dplyr::all_of(matchCols), ~ !is.na(.x))) |>
    dplyr::select("subject_id" = "person_id")

  totalPopByTarget <- distinctPool |>
    dplyr::inner_join(validPerson, by = "subject_id") |>
    dplyr::group_by(.data$target_cohort_id) |>
    dplyr::summarise("total_pop" = dplyr::n(), .groups = "drop") |>
    dplyr::collect() |>
    dplyr::mutate(
      "target_cohort_id" = as.integer(.data$target_cohort_id),
      "total_pop" = as.integer(.data$total_pop)
    )

  oneCohort <- distinctPool |>
    dplyr::inner_join(groupId, by = "subject_id")
  cdm[[target]] <- cdm[[target]] |>
    dplyr::inner_join(groupId, by = "subject_id")

  cdm[[oneCohortName]] <- oneCohort |>
    addRandPairId(byCols = c("target_cohort_id", "group_id")) |>
    dplyr::rename("pop_pair_id" = "pair_id") |>
    dplyr::compute(
      name = oneCohortName,
      logPrefix = "CohortConstructor_matchCohorts_oneCohort_"
    )

  popCounts <- cdm[[oneCohortName]] |>
    dplyr::group_by(.data$target_cohort_id, .data$group_id) |>
    dplyr::summarise("pop_n" = dplyr::n(), .groups = "drop") |>
    dplyr::collect() |>
    dplyr::mutate(
      "target_cohort_id" = as.integer(.data$target_cohort_id),
      "group_id" = as.integer(.data$group_id),
      "pop_n" = as.integer(.data$pop_n)
    )

  targetSubjects <- cdm[[target]] |>
    dplyr::select("cohort_definition_id", "target_cohort_id", "subject_id", "group_id") |>
    dplyr::distinct()

  caseCounts <- cdm[[oneCohortName]] |>
    dplyr::select("target_cohort_id", "subject_id", "group_id") |>
    dplyr::inner_join(targetSubjects, by = c("target_cohort_id", "subject_id", "group_id")) |>
    dplyr::group_by(.data$cohort_definition_id, .data$group_id) |>
    dplyr::summarise("case_n" = dplyr::n(), .groups = "drop") |>
    dplyr::collect() |>
    dplyr::mutate(
      "cohort_definition_id" = as.integer(.data$cohort_definition_id),
      "group_id" = as.integer(.data$group_id),
      "case_n" = as.integer(.data$case_n)
    )

  targetGroups <- cdm[[target]] |>
    dplyr::select("cohort_definition_id", "target_cohort_id", "group_id") |>
    dplyr::distinct() |>
    dplyr::collect() |>
    dplyr::mutate(
      "cohort_definition_id" = as.integer(.data$cohort_definition_id),
      "target_cohort_id" = as.integer(.data$target_cohort_id),
      "group_id" = as.integer(.data$group_id)
    )

  strata <- targetGroups |>
    dplyr::left_join(popCounts, by = c("target_cohort_id", "group_id")) |>
    dplyr::left_join(caseCounts, by = c("cohort_definition_id", "group_id")) |>
    dplyr::mutate(
      "pop_n" = dplyr::coalesce(.data$pop_n, 0L),
      "case_n" = dplyr::coalesce(.data$case_n, 0L),
      "avail_n" = .data$pop_n - .data$case_n
    )

  validPairs <- strata |>
    dplyr::filter(.data$avail_n > 0L) |>
    dplyr::select("cohort_definition_id", "group_id")

  activeCohortIds <- sort(unique(validPairs$cohort_definition_id))

  caseSummary <- caseCounts |>
    dplyr::group_by(.data$cohort_definition_id) |>
    dplyr::summarise("excl_case_n" = sum(.data$case_n), .groups = "drop")

  matchedSummary <- strata |>
    dplyr::filter(.data$avail_n > 0L) |>
    dplyr::group_by(.data$cohort_definition_id) |>
    dplyr::summarise("matched_n" = sum(.data$avail_n), .groups = "drop")

  attritionBase <- pairMap |>
    dplyr::select(
      "cohort_definition_id" = "pair_cohort_id",
      "target_cohort_id",
      "target_cohort_name"
    ) |>
    dplyr::left_join(totalPopByTarget, by = "target_cohort_id") |>
    dplyr::left_join(caseSummary, by = "cohort_definition_id") |>
    dplyr::left_join(matchedSummary, by = "cohort_definition_id") |>
    dplyr::mutate(
      "total_pop" = dplyr::coalesce(as.integer(.data$total_pop), 0L),
      "excl_case_n" = dplyr::coalesce(as.integer(.data$excl_case_n), 0L),
      "n_2" = as.integer(.data$total_pop - .data$excl_case_n),
      "n_3" = dplyr::coalesce(as.integer(.data$matched_n), 0L),
      "reason_1" = if (useTargetCohort) {
        paste0("First record per person in ", .data$target_cohort_name)
      } else {
        "First observation per person"
      }
    )

  controlAttrition <- dplyr::bind_rows(
    attritionBase |>
      dplyr::transmute(
        "cohort_definition_id" = .data$cohort_definition_id,
        "number_records" = .data$total_pop,
        "number_subjects" = .data$total_pop,
        "reason_id" = 1L,
        "reason" = .data$reason_1,
        "excluded_records" = 0L,
        "excluded_subjects" = 0L
      ),
    attritionBase |>
      dplyr::transmute(
        "cohort_definition_id" = .data$cohort_definition_id,
        "number_records" = .data$n_2,
        "number_subjects" = .data$n_2,
        "reason_id" = 2L,
        "reason" = "Exclude cases from controls",
        "excluded_records" = .data$excl_case_n,
        "excluded_subjects" = .data$excl_case_n
      ),
    attritionBase |>
      dplyr::transmute(
        "cohort_definition_id" = .data$cohort_definition_id,
        "number_records" = .data$n_3,
        "number_subjects" = .data$n_3,
        "reason_id" = 3L,
        "reason" = "Exclude individuals that do not have any match",
        "excluded_records" = as.integer(.data$n_2 - .data$n_3),
        "excluded_subjects" = as.integer(.data$n_2 - .data$n_3)
      )
  ) |>
    dplyr::arrange(.data$cohort_definition_id, .data$reason_id)

  cdm <- omopgenerics::insertTable(
    cdm = cdm,
    name = validPairsName,
    table = validPairs
  )

  cdm[[target]] <- cdm[[target]] |>
    dplyr::semi_join(
      cdm[[validPairsName]],
      by = c("cohort_definition_id", "group_id")
    ) |>
    dplyr::compute(
      name = target,
      logPrefix = "CohortConstructor_excludeNoMatched_target_"
    )

  if (useTargetCohort) {
    for (tgtId in unique(pairMap$target_cohort_id)) {
      tgtRows <- pairMap |> dplyr::filter(.data$target_cohort_id == !!tgtId)
      cdm[[target]] <- cdm[[target]] |>
        omopgenerics::recordCohortAttrition(
          reason = paste0("Exclude individuals that do not have any match in ", tgtRows$target_cohort_name[[1]]),
          cohortId = tgtRows$pair_cohort_id
        )
    }
  } else {
    cdm[[target]] <- cdm[[target]] |>
      omopgenerics::recordCohortAttrition("Exclude individuals that do not have any match")
  }

  toDrop <- c(validPairsName, groupMapName)
  cdm <- omopgenerics::dropSourceTable(cdm = cdm, name = toDrop[!is.na(toDrop)])

  list(
    cdm = cdm,
    oneCohortName = oneCohortName,
    activeCohortIds = activeCohortIds,
    controlAttrition = controlAttrition
  )
}

addMatchRandomId <- function(x) {
  if (omopgenerics::sourceType(x) == "sql server") {
    return(x |> dplyr::mutate("id" = !!dplyr::sql("CHECKSUM(NEWID())")))
  }
  x |> dplyr::mutate("id" = stats::runif(n = dplyr::n()))
}

addRandPairId <- function(x, byCols = c("cohort_definition_id", "group_id")) {
  x |>
    addMatchRandomId() |>
    dplyr::arrange(.data$id) |>
    dplyr::mutate(
      "pair_id" = dplyr::row_number(),
      .by = dplyr::all_of(byCols)
    ) |>
    dplyr::arrange() |>
    dplyr::select(-"id")
}

matchControlsByCohort <- function(cdm,
                                  target,
                                  control,
                                  oneCohortName,
                                  activeCohortIds,
                                  controlAttrition,
                                  pairMap,
                                  targetCohortTable,
                                  ratio,
                                  applyRatioInLoop,
                                  tablePrefix) {
  useTargetCohort <- !is.null(targetCohortTable)

  cdm[[target]] <- cdm[[target]] |>
    addRandPairId(byCols = c("cohort_definition_id", "group_id")) |>
    dplyr::mutate("cluster_id" = dplyr::row_number()) |>
    dplyr::compute(
      name = target,
      logPrefix = "CohortConstructor_infiniteMatching_target_"
    )

  cohortSetRef <- pairMap |>
    dplyr::select(
      "cohort_definition_id" = "pair_cohort_id",
      "cohort_name" = "matched_name"
    )

  if (length(activeCohortIds) == 0) {
    cdm[[control]] <- cdm[[target]] |>
      dplyr::filter(FALSE) |>
      dplyr::mutate("orig_pair_id" = 1L) |>
      dplyr::select(
        "cohort_definition_id",
        "subject_id",
        "cohort_start_date",
        "cohort_end_date",
        "cluster_id",
        "orig_pair_id"
      ) |>
      dplyr::compute(
        name = control,
        temporary = FALSE,
        logPrefix = "CohortConstructor_matchControl_empty_"
      ) |>
      omopgenerics::newCohortTable(
        cohortSetRef = cohortSetRef,
        cohortAttritionRef = controlAttrition,
        cohortCodelistRef = NULL,
        .softValidation = TRUE
      )

    if (useTargetCohort) {
      for (tgtId in unique(pairMap$target_cohort_id)) {
        tgtRows <- pairMap |> dplyr::filter(.data$target_cohort_id == !!tgtId)
        cdm[[control]] <- cdm[[control]] |>
          omopgenerics::recordCohortAttrition(
            reason = paste0("Exclude individuals not in ", tgtRows$target_cohort_name[[1]]),
            cohortId = tgtRows$pair_cohort_id
          )
      }
    } else {
      cdm[[control]] <- cdm[[control]] |>
        omopgenerics::recordCohortAttrition("Exclude individuals not in observation")
    }

    if (applyRatioInLoop) {
      cdm[[control]] <- cdm[[control]] |>
        omopgenerics::recordCohortAttrition("Exclude individuals to fulfil the ratio")
    }

    cdm[[target]] <- cdm[[target]] |>
      dplyr::select(-dplyr::any_of(c("pair_id", "group_id", "target_cohort_id")))
    cdm <- omopgenerics::dropSourceTable(cdm = cdm, name = oneCohortName)
    return(cdm)
  }

  if (!useTargetCohort) {
    obsPeriod <- cdm$observation_period |>
      dplyr::select(
        "subject_id" = "person_id",
        "period_start_date" = "observation_period_start_date",
        "cohort_end_date" = "observation_period_end_date"
      )
  }

  batchNames <- character(length(activeCohortIds))
  postObsCounts <- vector("list", length(activeCohortIds))
  outputQueries <- vector("list", length(activeCohortIds))

  for (i in seq_along(activeCohortIds)) {
    id <- as.integer(activeCohortIds[[i]])
    tgtId <- as.integer(pairMap$target_cohort_id[pairMap$pair_cohort_id == id])
    batchNm <- omopgenerics::uniqueTableName(tablePrefix)
    batchNames[[i]] <- batchNm

    target_i <- cdm[[target]] |>
      dplyr::filter(.data$cohort_definition_id == !!id)

    maxId_i <- target_i |>
      dplyr::group_by(.data$group_id) |>
      dplyr::summarise("max_id" = dplyr::n(), .groups = "drop")

    pool_i <- cdm[[oneCohortName]] |>
      dplyr::filter(.data$target_cohort_id == !!tgtId) |>
      dplyr::select(-"target_cohort_id")

    period_i <- if (useTargetCohort) {
      cdm[[targetCohortTable]] |>
        dplyr::filter(.data$cohort_definition_id == !!tgtId) |>
        dplyr::select(
          "subject_id",
          "period_start_date" = "cohort_start_date",
          "cohort_end_date"
        )
    } else {
      obsPeriod
    }

    matched_i <- pool_i |>
      dplyr::inner_join(maxId_i, by = "group_id") |>
      dplyr::anti_join(target_i, by = "subject_id") |>
      dplyr::mutate(
        "orig_pair_id" = .data$pop_pair_id,
        "pair_id" = ((.data$pop_pair_id - 1L) %% .data$max_id) + 1L
      ) |>
      dplyr::select(-"max_id", -"pop_pair_id") |>
      dplyr::inner_join(
        target_i |>
          dplyr::select("group_id", "pair_id", "cluster_id", "cohort_start_date"),
        by = c("group_id", "pair_id")
      ) |>
      dplyr::select(-"pair_id", -"group_id") |>
      dplyr::inner_join(period_i, by = "subject_id") |>
      dplyr::filter(
        .data$cohort_start_date <= .data$cohort_end_date &
          .data$cohort_start_date >= .data$period_start_date
      ) |>
      dplyr::mutate("cohort_definition_id" = as.integer(!!id)) |>
      dplyr::select(
        "cohort_definition_id",
        "subject_id",
        "cohort_start_date",
        "cohort_end_date",
        "cluster_id",
        "orig_pair_id"
      )

    cdm[[batchNm]] <- matched_i |>
      dplyr::compute(
        name = batchNm,
        temporary = FALSE,
        logPrefix = paste0("CohortConstructor_matchControl_c", id, "_")
      )

    if (applyRatioInLoop) {
      postObsCounts[[i]] <- cdm[[batchNm]] |>
        dplyr::summarise(
          "number_records" = dplyr::n(),
          "number_subjects" = dplyr::n_distinct(.data$subject_id)
        ) |>
        dplyr::collect() |>
        dplyr::mutate(
          "cohort_definition_id" = id,
          "number_records" = as.integer(.data$number_records),
          "number_subjects" = as.integer(.data$number_subjects)
        )

      outputQueries[[i]] <- sampleMatchRatio(cdm[[batchNm]], ratio)
    } else {
      outputQueries[[i]] <- cdm[[batchNm]]
    }
  }

  combinedControl <- if (length(outputQueries) == 1) {
    outputQueries[[1]]
  } else {
    purrr::reduce(outputQueries, dplyr::union_all)
  }

  if (applyRatioInLoop) {
    obsSummary <- dplyr::bind_rows(postObsCounts)
    step3 <- controlAttrition |>
      dplyr::filter(.data$reason_id == 3L) |>
      dplyr::select("cohort_definition_id", "prev_rec" = "number_records", "prev_sub" = "number_subjects") |>
      dplyr::left_join(
        pairMap |> dplyr::select("cohort_definition_id" = "pair_cohort_id", "target_cohort_name"),
        by = "cohort_definition_id"
      )

    step4 <- step3 |>
      dplyr::left_join(obsSummary, by = "cohort_definition_id") |>
      dplyr::transmute(
        "cohort_definition_id" = .data$cohort_definition_id,
        "number_records" = dplyr::coalesce(.data$number_records, 0L),
        "number_subjects" = dplyr::coalesce(.data$number_subjects, 0L),
        "reason_id" = 4L,
        "reason" = if (useTargetCohort) {
          paste0("Exclude individuals not in ", .data$target_cohort_name)
        } else {
          "Exclude individuals not in observation"
        },
        "excluded_records" = as.integer(.data$prev_rec - dplyr::coalesce(.data$number_records, 0L)),
        "excluded_subjects" = as.integer(.data$prev_sub - dplyr::coalesce(.data$number_subjects, 0L))
      )

    controlAttrition <- dplyr::bind_rows(controlAttrition, step4) |>
      dplyr::arrange(.data$cohort_definition_id, .data$reason_id)

    cdm[[control]] <- combinedControl |>
      dplyr::relocate(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
      dplyr::compute(
        name = control,
        temporary = FALSE,
        logPrefix = "CohortConstructor_controlFinal_"
      ) |>
      omopgenerics::newCohortTable(
        cohortSetRef = cohortSetRef,
        cohortAttritionRef = controlAttrition,
        cohortCodelistRef = NULL,
        .softValidation = TRUE
      ) |>
      omopgenerics::recordCohortAttrition("Exclude individuals to fulfil the ratio")
  } else {
    cdm[[control]] <- combinedControl |>
      dplyr::relocate(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
      dplyr::compute(
        name = control,
        temporary = FALSE,
        logPrefix = "CohortConstructor_observationControl_"
      ) |>
      omopgenerics::newCohortTable(
        cohortSetRef = cohortSetRef,
        cohortAttritionRef = controlAttrition,
        cohortCodelistRef = NULL,
        .softValidation = TRUE
      )

    if (useTargetCohort) {
      for (tgtId in unique(pairMap$target_cohort_id)) {
        tgtRows <- pairMap |> dplyr::filter(.data$target_cohort_id == !!tgtId)
        cdm[[control]] <- cdm[[control]] |>
          omopgenerics::recordCohortAttrition(
            reason = paste0("Exclude individuals not in ", tgtRows$target_cohort_name[[1]]),
            cohortId = tgtRows$pair_cohort_id
          )
      }
    } else {
      cdm[[control]] <- cdm[[control]] |>
        omopgenerics::recordCohortAttrition("Exclude individuals not in observation")
    }
  }

  cdm[[target]] <- cdm[[target]] |>
    dplyr::select(-dplyr::any_of(c("pair_id", "group_id", "target_cohort_id")))

  cdm <- omopgenerics::dropSourceTable(cdm = cdm, name = c(oneCohortName, batchNames))

  return(cdm)
}

observationTarget <- function(cdm, target, control, pairMap, targetCohortTable) {
  res <- cdm[[target]] |>
    dplyr::semi_join(cdm[[control]], by = "cluster_id") |>
    dplyr::compute(
      name = target,
      temporary = FALSE,
      logPrefix = "CohortConstructor_observationTarget_"
    )

  if (!is.null(targetCohortTable)) {
    for (tgtId in unique(pairMap$target_cohort_id)) {
      tgtRows <- pairMap |> dplyr::filter(.data$target_cohort_id == !!tgtId)
      res <- res |>
        omopgenerics::recordCohortAttrition(
          reason = paste0("No possible pairs in ", tgtRows$target_cohort_name[[1]]),
          cohortId = tgtRows$pair_cohort_id
        )
    }
  } else {
    res <- res |>
      omopgenerics::recordCohortAttrition(reason = "No possible pairs in observation")
  }

  res
}

sampleMatchRatio <- function(x, ratio) {
  ratioInt <- as.integer(floor(ratio))
  x |>
    dplyr::group_by(.data$cluster_id) |>
    dplyr::arrange(.data$orig_pair_id) |>
    dplyr::filter(dplyr::row_number() <= .env$ratioInt) |>
    dplyr::ungroup() |>
    dplyr::arrange() |>
    dplyr::select(-"orig_pair_id")
}

checkRatio <- function(x, ratio) {
  if (!is.infinite(ratio)) {
    x <- sampleMatchRatio(x, ratio) |>
      dplyr::compute(
        name = tableName(x),
        temporary = FALSE,
        logPrefix = "CohortConstructor_checkRatio_"
      ) |>
      omopgenerics::recordCohortAttrition("Exclude individuals to fulfil the ratio")
  }
  return(x)
}

#' Generate a new matched cohort
#'
#' @description
#' `matchCohorts()` generates a new cohort matched to individuals in an
#' existing cohort. Individuals can be matched based on year of birth and sex.
#' Matching is done at the record level, so if individuals have multiple
#' cohort entries they can be matched to different individuals for each of their
#' records.
#'
#' Two new cohorts will be created when matching. The first is those
#' cohort entries which were matched (`"_sampled"` is added to the original
#' cohort name for this cohort). The other is the matches found from the
#' database population (`"_matched"` is added to the original cohort name
#' for this cohort).
#'
#' @details
#' For each target cohort, `matchCohorts()` removes cases from the database
#' population, randomly pairs eligible controls with target records sharing the
#' same matching characteristics (sex and/or year of birth), keeps only controls
#' who are in observation on their paired target record's start date, and caps
#' the number of controls per target record at `ratio`. Target records with no
#' eligible control in observation are excluded.
#'
#' To speed up matching when multiple cohorts are processed together, the same
#' random ordering of the database population is reused across all cohorts in
#' the call. This means the same individuals are more likely to be selected as
#' controls across different cohorts. Each matched cohort is still a valid
#' random sample on its own, but if you need completely independent control
#' groups across cohorts, run `matchCohorts()` separately for each `cohortId`.
#'
#' @inheritParams cohortDoc
#' @inheritParams cohortIdSubsetDoc
#' @inheritParams nameDoc
#' @inheritParams keepOriginalCohortsDoc
#' @param matchSex `TRUE` or `FALSE`. If TRUE, matched on sex.
#' @param matchYearOfBirth  `TRUE` or `FALSE`. If TRUE, matched on year of birth.
#' @param ratio Numeric of length 1 (`>= 0`) specifying the number of allowed
#'   matches per record in the target cohort. Must be at least `1`.
#' @inheritParams softValidationDoc
#'
#' @return A `cohort_table` object stored in the `cdm` containing the matched
#'   target (`"_sampled"`) and control (`"_matched"`) cohorts, plus the
#'   original cohorts when `keepOriginalCohorts = TRUE`. Cohort settings
#'   include the additional columns `target_table_name`,
#'   `target_cohort_id`, `target_cohort_name`, `match_sex`,
#'   `match_year_of_birth`, and `match_status`. Returns an empty cohort
#'   table with a warning if `cohortId` is empty or invalid.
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
#'     matchSex = TRUE,
#'     matchYearOfBirth = TRUE,
#'     ratio = 1)
#' cdm$new_matched_cohort
#' }
matchCohorts <- function(cohort,
                         cohortId = NULL,
                         matchSex = TRUE,
                         matchYearOfBirth = TRUE,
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
  omopgenerics::assertLogical(matchSex, length = 1)
  omopgenerics::assertLogical(matchYearOfBirth, length = 1)
  omopgenerics::assertLogical(.softValidation)

  if (length(cohortId) == 0) {
    cli::cli_warn("Returning empty cohort as `cohortId` is not valid.")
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

  cli::cli_inform(c("*" = "{length(cohortId)} cohort{?s} to be matched."))
  groupRes <- getMatchGroupId(
    matchSex = matchSex,
    matchYearOfBirth = matchYearOfBirth,
    cdm = cdm,
    target = target,
    tablePrefix = tablePrefix
  )
  cdm <- groupRes$cdm

  cli::cli_inform(c("i" = "Preparing pre-shuffled population strata and filtering unmatched target records."))
  prep <- preparePopulationAndTarget(
    cdm = cdm,
    target = target,
    groupId = groupRes$groupId,
    groupMapName = groupRes$groupMapName,
    matchSex = matchSex,
    matchYearOfBirth = matchYearOfBirth,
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
    ratio = ratio,
    applyRatioInLoop = ratioAppliedInLoop,
    tablePrefix = tablePrefix
  )

  cli::cli_inform(c("*" = "Excluding target records whose pair is not in observation"))
  cdm[[target]] <- observationTarget(cdm, target, control)

  if (!ratioAppliedInLoop && !is.infinite(ratio)) {
    cli::cli_inform(c("*" = "Adjusting ratio"))
    cdm[[control]] <- checkRatio(cdm[[control]], ratio)
  }

  cdm[[control]] <- cdm[[control]] |>
    dplyr::select(-dplyr::any_of("orig_pair_id")) |>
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
              "cohort_name" = paste0(.data$cohort_name, "_sampled")
            ) |>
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
        ),
      .softValidation = .softValidation
    )
  cdm[[target]] <- cdm[[target]] |>
    dplyr::relocate(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
    omopgenerics::newCohortTable(
      cohortSetRef = settings(cdm[[target]]) |>
        dplyr::select("cohort_definition_id", "cohort_name") |>
        dplyr::mutate(
          "cohort_name" = paste0(.data$cohort_name, "_sampled")
        ) |>
        dplyr::mutate(
          "target_table_name" = omopgenerics::tableName(cohort),
          "target_cohort_id" = .data$cohort_definition_id,
          "target_cohort_name" = .data$cohort_name,
          "match_sex" = .env$matchSex,
          "match_year_of_birth" = .env$matchYearOfBirth,
          "match_status" = "target"
        ),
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

getMatchGroupId <- function(matchSex, matchYearOfBirth, cdm, target, tablePrefix) {
  matchCols <- c("gender_concept_id"[matchSex], "year_of_birth"[matchYearOfBirth])

  if (length(matchCols) == 0) {
    return(list(cdm = cdm, groupId = NULL, groupMapName = NULL))
  }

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
                                       matchSex,
                                       matchYearOfBirth,
                                       tablePrefix) {
  oneCohortName <- omopgenerics::uniqueTableName(tablePrefix)
  validPairsName <- omopgenerics::uniqueTableName(tablePrefix)
  matchCols <- c("gender_concept_id"[matchSex], "year_of_birth"[matchYearOfBirth])

  distinctObs <- cdm[["observation_period"]] |>
    dplyr::select("subject_id" = "person_id") |>
    dplyr::distinct()

  if (length(matchCols) > 0) {
    validPerson <- cdm$person |>
      dplyr::filter(dplyr::if_all(dplyr::all_of(matchCols), ~ !is.na(.x))) |>
      dplyr::select("subject_id" = "person_id")
    totalPop <- distinctObs |>
      dplyr::inner_join(validPerson, by = "subject_id") |>
      dplyr::summarise("n" = dplyr::n()) |>
      dplyr::pull("n") |>
      as.integer()
  } else {
    totalPop <- distinctObs |>
      dplyr::summarise("n" = dplyr::n()) |>
      dplyr::pull("n") |>
      as.integer()
  }

  if (is.null(groupId)) {
    oneCohort <- distinctObs |>
      dplyr::mutate("group_id" = 1L)
    cdm[[target]] <- cdm[[target]] |>
      dplyr::mutate("group_id" = 1L)
  } else {
    oneCohort <- distinctObs |>
      dplyr::inner_join(groupId, by = "subject_id")
    cdm[[target]] <- cdm[[target]] |>
      dplyr::inner_join(groupId, by = "subject_id")
  }

  cdm[[oneCohortName]] <- oneCohort |>
    addRandPairId(byCols = "group_id") |>
    dplyr::rename("pop_pair_id" = "pair_id") |>
    dplyr::compute(
      name = oneCohortName,
      logPrefix = "CohortConstructor_matchCohorts_oneCohort_"
    )

  popCounts <- cdm[[oneCohortName]] |>
    dplyr::group_by(.data$group_id) |>
    dplyr::summarise("pop_n" = dplyr::n(), .groups = "drop") |>
    dplyr::collect() |>
    dplyr::mutate(
      "group_id" = as.integer(.data$group_id),
      "pop_n" = as.integer(.data$pop_n)
    )

  # 4. Compute case counts per (cohort_definition_id, group_id)
  targetSubjects <- cdm[[target]] |>
    dplyr::select("cohort_definition_id", "subject_id", "group_id") |>
    dplyr::distinct()

  caseCounts <- cdm[[oneCohortName]] |>
    dplyr::select("subject_id", "group_id") |>
    dplyr::inner_join(targetSubjects, by = c("subject_id", "group_id")) |>
    dplyr::group_by(.data$cohort_definition_id, .data$group_id) |>
    dplyr::summarise("case_n" = dplyr::n(), .groups = "drop") |>
    dplyr::collect() |>
    dplyr::mutate(
      "cohort_definition_id" = as.integer(.data$cohort_definition_id),
      "group_id" = as.integer(.data$group_id),
      "case_n" = as.integer(.data$case_n)
    )

  targetGroups <- cdm[[target]] |>
    dplyr::select("cohort_definition_id", "group_id") |>
    dplyr::distinct() |>
    dplyr::collect() |>
    dplyr::mutate(
      "cohort_definition_id" = as.integer(.data$cohort_definition_id),
      "group_id" = as.integer(.data$group_id)
    )

  strata <- targetGroups |>
    dplyr::left_join(popCounts, by = "group_id") |>
    dplyr::left_join(caseCounts, by = c("cohort_definition_id", "group_id")) |>
    dplyr::mutate(
      "pop_n" = dplyr::coalesce(.data$pop_n, 0L),
      "case_n" = dplyr::coalesce(.data$case_n, 0L),
      "avail_n" = .data$pop_n - .data$case_n
    )

  validPairs <- strata |>
    dplyr::filter(.data$avail_n > 0L) |>
    dplyr::select("cohort_definition_id", "group_id")

  cohortIds <- as.integer(settings(cdm[[target]])$cohort_definition_id)
  activeCohortIds <- sort(unique(validPairs$cohort_definition_id))

  caseSummary <- caseCounts |>
    dplyr::group_by(.data$cohort_definition_id) |>
    dplyr::summarise("excl_case_n" = sum(.data$case_n), .groups = "drop")

  matchedSummary <- strata |>
    dplyr::filter(.data$avail_n > 0L) |>
    dplyr::group_by(.data$cohort_definition_id) |>
    dplyr::summarise("matched_n" = sum(.data$avail_n), .groups = "drop")

  attritionBase <- dplyr::tibble("cohort_definition_id" = cohortIds) |>
    dplyr::left_join(caseSummary, by = "cohort_definition_id") |>
    dplyr::left_join(matchedSummary, by = "cohort_definition_id") |>
    dplyr::mutate(
      "excl_case_n" = dplyr::coalesce(as.integer(.data$excl_case_n), 0L),
      "n_2" = as.integer(totalPop - .data$excl_case_n),
      "n_3" = dplyr::coalesce(as.integer(.data$matched_n), 0L)
    )

  controlAttrition <- dplyr::bind_rows(
    attritionBase |>
      dplyr::transmute(
        "cohort_definition_id" = .data$cohort_definition_id,
        "number_records" = totalPop,
        "number_subjects" = totalPop,
        "reason_id" = 1L,
        "reason" = "First observation per person",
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
    ) |>
    omopgenerics::recordCohortAttrition("Exclude individuals that do not have any match")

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
                                  ratio,
                                  applyRatioInLoop,
                                  tablePrefix) {
  cdm[[target]] <- cdm[[target]] |>
    addRandPairId(byCols = c("cohort_definition_id", "group_id")) |>
    dplyr::mutate("cluster_id" = dplyr::row_number()) |>
    dplyr::compute(
      name = target,
      logPrefix = "CohortConstructor_infiniteMatching_target_"
    )

  cohortSetRef <- settings(cdm[[target]]) |>
    dplyr::select("cohort_definition_id", "cohort_name") |>
    dplyr::mutate("cohort_name" = paste0(.data$cohort_name, "_matched"))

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
      ) |>
      omopgenerics::recordCohortAttrition("Exclude individuals not in observation")

    if (applyRatioInLoop) {
      cdm[[control]] <- cdm[[control]] |>
        omopgenerics::recordCohortAttrition("Exclude individuals to fulfil the ratio")
    }

    cdm[[target]] <- cdm[[target]] |>
      dplyr::select(-"pair_id", -"group_id")
    cdm <- omopgenerics::dropSourceTable(cdm = cdm, name = oneCohortName)
    return(cdm)
  }

  obsPeriod <- cdm$observation_period |>
    dplyr::select(
      "subject_id" = "person_id",
      "observation_period_start_date",
      "cohort_end_date" = "observation_period_end_date"
    )

  batchNames <- character(length(activeCohortIds))
  postObsCounts <- vector("list", length(activeCohortIds))
  outputQueries <- vector("list", length(activeCohortIds))

  for (i in seq_along(activeCohortIds)) {
    id <- as.integer(activeCohortIds[[i]])
    batchNm <- omopgenerics::uniqueTableName(tablePrefix)
    batchNames[[i]] <- batchNm

    target_i <- cdm[[target]] |>
      dplyr::filter(.data$cohort_definition_id == !!id)

    maxId_i <- target_i |>
      dplyr::group_by(.data$group_id) |>
      dplyr::summarise("max_id" = dplyr::n(), .groups = "drop")

    matched_i <- cdm[[oneCohortName]] |>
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
      dplyr::inner_join(obsPeriod, by = "subject_id") |>
      dplyr::filter(
        .data$cohort_start_date <= .data$cohort_end_date &
          .data$cohort_start_date >= .data$observation_period_start_date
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
      dplyr::select("cohort_definition_id", "prev_rec" = "number_records", "prev_sub" = "number_subjects")

    step4 <- step3 |>
      dplyr::left_join(obsSummary, by = "cohort_definition_id") |>
      dplyr::transmute(
        "cohort_definition_id" = .data$cohort_definition_id,
        "number_records" = dplyr::coalesce(.data$number_records, 0L),
        "number_subjects" = dplyr::coalesce(.data$number_subjects, 0L),
        "reason_id" = 4L,
        "reason" = "Exclude individuals not in observation",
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
      ) |>
      omopgenerics::recordCohortAttrition("Exclude individuals not in observation")
  }

  cdm[[target]] <- cdm[[target]] |>
    dplyr::select(-"pair_id", -"group_id")

  cdm <- omopgenerics::dropSourceTable(cdm = cdm, name = c(oneCohortName, batchNames))

  return(cdm)
}

observationTarget <- function(cdm, target, control) {
  cdm[[target]] |>
    dplyr::semi_join(cdm[[control]], by = "cluster_id") |>
    dplyr::compute(
      name = target,
      temporary = FALSE,
      logPrefix = "CohortConstructor_observationTarget_"
    ) |>
    omopgenerics::recordCohortAttrition(reason = "No possible pairs in observation")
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

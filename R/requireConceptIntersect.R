#' Require cohort subjects to have (or not have) events of a concept list
#'
#' @description
#' `requireConceptIntersect()` filters a cohort table based on a requirement
#' that an individual is seen (or not seen) to have events related to a concept
#' list in some time window around an index date.
#'
#' @inheritParams requireIntersectDoc
#' @inheritParams cohortDoc
#' @inheritParams cohortIdModifyDoc
#' @inheritParams windowDoc
#' @inheritParams nameDoc
#' @inheritParams conceptSetDoc
#' @inheritParams atFirstDoc
#' @inheritParams softValidationDoc
#'
#' @return The filtered `cohort_table` object stored as a non-temporary table
#'   under `name` in the `cdm`, with updated attrition and cohort
#'   codelist for the specified `cohortId` (cohorts not in `cohortId`
#'   are kept unchanged). If `cohortId` is invalid or `conceptSet` is
#'   empty, the entry cohort is returned unchanged after emitting a
#'   warning or message.
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#'
#' cdm$cohort2 <- requireConceptIntersect(
#'   cohort = cdm$cohort1,
#'   conceptSet = list(a = 194152),
#'   window = c(-Inf, 0),
#'   name = "cohort2")
#' }
requireConceptIntersect <- function(cohort,
                                    conceptSet,
                                    window,
                                    intersections = c(1, Inf),
                                    cohortId = NULL,
                                    combinationCriteria = "all",
                                    indexDate = "cohort_start_date",
                                    targetStartDate = "event_start_date",
                                    targetEndDate = "event_end_date",
                                    inObservation = TRUE,
                                    censorDate = NULL,
                                    atFirst = FALSE,
                                    name = tableName(cohort),
                                    .softValidation = FALSE) {
  # checks
  name <- validateNameArgumentInternal(missing(name), name, tableName(cohort))
  cohort <- omopgenerics::validateCohortArgument(cohort)
  validateCohortColumn(indexDate, cohort, class = "date")
  cdm <- omopgenerics::validateCdmArgument(omopgenerics::cdmReference(cohort))
  window <- omopgenerics::validateWindowArgument(window)
  if (length(window) > 1) {
    cli::cli_abort("Only one time window can be considered, but more than one has been specified: {window}")
  }
  cohortId <- omopgenerics::validateCohortIdArgument({{cohortId}}, cohort, validation = "warning")
  conceptSet <- omopgenerics::validateConceptSetArgument(conceptSet, cdm)
  intersections <- validateIntersections(intersections)
  combinationCriteria <- validateIntersections(
    combinationCriteria,
    name = "combinationCriteria",
    maxCombinations = length(conceptSet)
  )
  omopgenerics::assertLogical(atFirst, length = 1)
  omopgenerics::assertLogical(.softValidation, length = 1)

  if (length(cohortId) == 0) {
    cli::cli_warn("Returning entry cohort as `cohortId` is not valid.")
    # return entry cohort as cohortId is used to modify not subset
    cdm[[name]] <- cohort |> dplyr::compute(name = name, temporary = FALSE,
                                            logPrefix = "CohortConstructor_requireConceptIntersect_entry_1_")
    return(cdm[[name]])
  }

  if (length(conceptSet) == 0) {
    cli::cli_inform("Returning entry cohort as `conceptSet` is empty.")
    # return entry cohort as cohortId is used to modify not subset
    cdm[[name]] <- cohort |> dplyr::compute(name = name, temporary = FALSE,
                                            logPrefix = "CohortConstructor_requireConceptIntersect_entry_2_")
    return(cdm[[name]])
  }

  lower_limit <- as.integer(intersections[[1]])
  upper_limit <- intersections[[2]]
  upper_limit[is.infinite(upper_limit)] <- 999999L
  upper_limit <- as.integer(upper_limit)

  combinations_lower_limit <- as.integer(combinationCriteria[[1]])
  combinations_upper_limit <- combinationCriteria[[2]]
  combinations_upper_limit[is.infinite(combinations_upper_limit)] <- 999999L

  window_start <- window[[1]][1]
  window_end <- window[[1]][2]

  if (length(conceptSet) == 0) {
    cli::cli_inform(c("i" = "Empty codelist provided, returning input cohort"))
    return(
      cohort |>
        dplyr::compute(
          name = name, temporary = FALSE,
          logPrefix = "CohortConstructor_requireConceptIntersect_emptyConcept_"
        )
    )
  }

  # temp tables
  tablePrefix <- omopgenerics::tmpPrefix()
  tmpNewCohort <- omopgenerics::uniqueTableName(tablePrefix)
  tmpUnchanged <- omopgenerics::uniqueTableName(tablePrefix)
  cdm <- filterCohortInternal(cdm, cohort, cohortId, tmpNewCohort, tmpUnchanged)
  newCohort <- cdm[[tmpNewCohort]]

  intersectCol <- uniqueColumnName(newCohort)
  newCohort <- newCohort |>
    PatientProfiles::addConceptIntersectCount(
      conceptSet = conceptSet,
      indexDate = indexDate,
      targetStartDate = targetStartDate,
      targetEndDate = targetEndDate,
      window = window,
      censorDate = censorDate,
      inObservation = inObservation,
      nameStyle = "intersect_{concept_name}",
      name = tmpNewCohort
    )

  intersectCols <- names(conceptSet)
  intersectCols <- paste0("intersect_", intersectCols)

  missCount <- newCohort |>
    dplyr::filter(!!!glue::glue("is.na(.data${intersectCols[1]})") |> rlang::parse_exprs()) |>
    dplyr::tally() |>
    dplyr::pull("n")
  if (missCount > 0) {
    if (window_end < 0) {
      cli::cli_inform("A total of {missCount} records do not have at least {abs(window_end)} days of prior observation and so will be dropped.")
      cli::cli_inform("Adding requirement of {abs(window_end)} days of prior observation")
      newCohort <- newCohort |>
        requirePriorObservation(minPriorObservation = abs(window_end),
                                cohortId = cohortId,
                                indexDate = indexDate,
                                atFirst = atFirst,
                                name = tableName(newCohort))
    } else if (window_start > 0) {
      cli::cli_inform("A total of {missCount} records do not have at least {window_start} days of future observation and so will be dropped.")
      cli::cli_inform("Adding requirement of {window_start} days of future observation")
      newCohort <- newCohort |>
        requireFutureObservation(minFutureObservation = window_start,
                                 cohortId = cohortId,
                                 indexDate = indexDate,
                                 atFirst = atFirst,
                                 name = tableName(newCohort))
    }
  }

  newCohort <- applyCohortRequirement(
    cdm, newCohort, tmpNewCohort, atFirst, lower_limit, upper_limit,
    intersectCols, combinations_lower_limit, combinations_upper_limit
  )

  # attrition
  reason <- intersectConceptAttritionReason(
    intersections, combinationCriteria, names(conceptSet), window_start, window_end,
    indexDate, censorDate, atFirst
  )

  # codelist
  newCodelist <- getIntersectionCodelist(
    cohort, cohortId, conceptSetToCohortCodelist(conceptSet)
  )

  if (isTRUE(needsIdFilter(cohort, cohortId))) {
    newCohort <- newCohort |>
      # join non modified cohorts
      dplyr::union_all(
        cdm[[tmpUnchanged]] |>
          dplyr::select(dplyr::all_of(colnames(newCohort)))
      ) |>
      dplyr::compute(name = tmpNewCohort, temporary = FALSE,
                     logPrefix = "CohortConstructor_requireConceptIntersect_union_")
  }

  # cohort
  newCohort <- newCohort |>
    dplyr::compute(
      name = name, temporary = FALSE,
      logPrefix = "CohortConstructor_requireConceptIntersect_join_"
    ) |>
    omopgenerics::newCohortTable(
      .softValidation = .softValidation, cohortCodelistRef = newCodelist
    ) |>
    omopgenerics::recordCohortAttrition(reason = reason, cohortId = cohortId)

  omopgenerics::dropSourceTable(cdm = cdm, name = dplyr::starts_with(tablePrefix))

  addIndex(
    cohort = newCohort,
    cols = c("subject_id", "cohort_start_date")
  )

  return(newCohort)
}

getIntersectionCodelist <- function(cohort, cohortId, codelist) {
  criteria <- "inclusion criteria"
  intersectCodelist <- lapply(
    as.list(cohortId),
    function(x, tab = codelist) {
      tab |>
        dplyr::mutate(cohort_definition_id = .env$x) |>
        dplyr::select(!dplyr::any_of(c("type", "codelist_type")))
    }) |>
    dplyr::bind_rows() |>
    dplyr::mutate(type = .env$criteria)
  newCodelist <- attr(cohort, "cohort_codelist") |>
    dplyr::collect() |>
    dplyr::rename(type = dplyr::any_of("codelist_type")) |>
    dplyr::union(intersectCodelist) |>
    dplyr::arrange(.data$cohort_definition_id)
  return(newCodelist)
}

completeAttritionReason <- function(reason, censorDate, atFirst) {
  if (!is.null(censorDate)) {
    reason <- glue::glue("{reason}, censoring at {censorDate}")
  }
  if (atFirst) {
    reason <- glue::glue("{reason}. Requirement applied to the first entry")
  }
  return(reason)
}

intersectConceptAttritionReason <- function(intersections,
                                            combinationCriteria,
                                            targetName,
                                            windowStart,
                                            windowEnd,
                                            indexDate,
                                            censorDate,
                                            atFirst) {
  if (length(targetName) > 1) {
    reason <- paste0(
      "Require ", formatRange(intersections),
      " for ", formatCombo(combinationCriteria, length(targetName)),
      "concept sets: ", glue::glue_collapse(targetName, sep = ", ", last = " and "),
      ". Intersection window: ", windowStart, " to ",
      windowEnd, " days relative to ", indexDate
    )
  } else {
    reason <- paste0(
      "Require ", formatRange(intersections),
      " with concept set ", targetName,
      ". Intersection window: ", windowStart, " to ",
      windowEnd, " days relative to ", indexDate
    )
  }
  reason <- completeAttritionReason(reason, censorDate, atFirst)

  return(reason)
}

#' Require cohort subjects are present (or absent) in another cohort
#'
#' @description
#' `requireCohortIntersect()` filters a cohort table based on a requirement
#' that an individual is seen (or not seen) in another cohort in some time
#' window around an index date.
#'
#' @inheritParams requireIntersectDoc
#' @inheritParams cohortDoc
#' @inheritParams cohortIdModifyDoc
#' @inheritParams windowDoc
#' @inheritParams nameDoc
#' @inheritParams atFirstDoc
#' @inheritParams softValidationDoc
#'
#' @return A `cohort_table` object with only those entries satisfying the
#'   criteria for the specified `cohortId` (cohorts not in `cohortId`
#'   are kept unchanged), with attrition recorded. If `cohortId` is
#'   invalid (length 0), the entry `cohort` is returned unchanged with a
#'   warning.
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#' cdm$cohort1 |>
#'   requireCohortIntersect(targetCohortTable = "cohort2",
#'                          targetCohortId = 1,
#'                          indexDate = "cohort_start_date",
#'                          window = c(-Inf, 0))
#' }
requireCohortIntersect <- function(cohort,
                                   targetCohortTable,
                                   window,
                                   intersections = c(1, Inf),
                                   cohortId = NULL,
                                   targetCohortId = NULL,
                                   combinationCriteria = "all",
                                   indexDate = "cohort_start_date",
                                   targetStartDate = "cohort_start_date",
                                   targetEndDate = "cohort_end_date",
                                   censorDate = NULL,
                                   atFirst = FALSE,
                                   name = tableName(cohort),
                                   .softValidation = FALSE) {
  # checks
  name <- validateNameArgumentInternal(missing(name), name, tableName(cohort))
  cohort <- omopgenerics::validateCohortArgument(cohort)
  validateCohortColumn(indexDate, cohort, class = "date")
  cdm <- omopgenerics::validateCdmArgument(omopgenerics::cdmReference(cohort))
  omopgenerics::validateCohortArgument(cdm[[targetCohortTable]])
  window <- omopgenerics::validateWindowArgument(window)
  cohortId <- omopgenerics::validateCohortIdArgument(
    {{cohortId}}, cohort, validation = "warning"
  )
  targetCohortId <- omopgenerics::validateCohortIdArgument(
    {{targetCohortId}}, cdm[[targetCohortTable]], validation = "error"
  )
  intersections <- validateIntersections(intersections)
  combinationCriteria <- validateIntersections(
    combinationCriteria,
    name = "combinationCriteria",
    maxCombinations = omopgenerics::settings(cdm[[targetCohortTable]]) |>
      dplyr::filter(.data$cohort_definition_id %in% .env$targetCohortId) |>
      dplyr::pull("cohort_definition_id") |>
      length()
  )
  omopgenerics::assertLogical(atFirst, length = 1)
  omopgenerics::assertLogical(.softValidation, length = 1)

  if (length(cohortId) == 0) {
    cli::cli_warn("Returning entry cohort as `cohortId` is not valid.")
    # return entry cohort as cohortId is used to modify not subset
    cdm[[name]] <- cohort |> dplyr::compute(name = name, temporary = FALSE,
                                            logPrefix = "CohortConstructor_requireCohortIntersect_entry_1_")
    return(cdm[[name]])
  }

  # Fix ranges
  lower_limit <- as.integer(intersections[[1]])
  upper_limit <- intersections[[2]]
  upper_limit[is.infinite(upper_limit)] <- 999999L

  combinations_lower_limit <- as.integer(combinationCriteria[[1]])
  combinations_upper_limit <- combinationCriteria[[2]]
  combinations_upper_limit[is.infinite(combinations_upper_limit)] <- 999999L

  window_start <- window[[1]][1]
  window_end <- window[[1]][2]

  # Check if the target cohort is empty for the specified targetCohortId
  targetCohortToCheck <- cdm[[targetCohortTable]]
  if (isTRUE(needsIdFilter(cohort = cdm[[targetCohortTable]], cohortId = targetCohortId))) {
    targetCohortToCheck <- targetCohortToCheck |>
      dplyr::filter(.data$cohort_definition_id %in% .env$targetCohortId)
  }
  targetCohortCount <- targetCohortToCheck |>
    dplyr::tally() |>
    dplyr::pull("n")
  if (targetCohortCount == 0) {
    if (lower_limit == 0) {
      cli::cli_inform("Target cohort is empty. No subjects will be excluded from the result.")
    } else {
      cli::cli_inform("Target cohort is empty. All subjects will be excluded from the result.")
    }
  }

  if (length(targetCohortTable) > 1) {
    cli::cli_abort("Only one target cohort table is supported")
  }

  if (is.null(targetCohortId)) {
    targetCohortId <- omopgenerics::settings(cdm[[targetCohortTable]]) |>
      dplyr::pull("cohort_definition_id")
  }

  target_name <- cdm[[targetCohortTable]] |>
    omopgenerics::settings() |>
    dplyr::filter(.data$cohort_definition_id %in% .env$targetCohortId) |>
    dplyr::pull("cohort_name")

  # temp tables
  tablePrefix <- omopgenerics::tmpPrefix()
  tmpNewCohort <- omopgenerics::uniqueTableName(tablePrefix)
  tmpUnchanged <- omopgenerics::uniqueTableName(tablePrefix)
  cdm <- filterCohortInternal(cdm, cohort, cohortId, tmpNewCohort, tmpUnchanged)
  newCohort <- cdm[[tmpNewCohort]]

  # requirement
  newCohort <- newCohort |>
    PatientProfiles::addCohortIntersectCount(
      targetCohortTable = targetCohortTable,
      targetCohortId = targetCohortId,
      indexDate = indexDate,
      targetStartDate = targetStartDate,
      targetEndDate = targetEndDate,
      window = window,
      censorDate = censorDate,
      nameStyle = "intersect_{cohort_name}",
      name = tmpNewCohort
    )

  intersectCols <- settings(cdm[[targetCohortTable]]) |>
    dplyr::filter(.data$cohort_definition_id %in% .env$targetCohortId) |>
    dplyr::pull("cohort_name")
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

  # attrition reason
  reason <- intersectCohortAttritionReason(
    intersections, combinationCriteria, target_name, window_start, window_end,
    indexDate, censorDate, atFirst
  )

  # codelist
  targetCodelist <- attr(cdm[[targetCohortTable]], "cohort_codelist") |>
    dplyr::filter(.data$cohort_definition_id %in% .env$targetCohortId) |>
    dplyr::collect()
  newCodelist <- getIntersectionCodelist(
    cohort, cohortId, targetCodelist
  )

  if (isTRUE(needsIdFilter(cohort, cohortId))) {
    newCohort <- newCohort |>
      # join non modified cohorts
      dplyr::union_all(
        cdm[[tmpUnchanged]] |>
          dplyr::select(dplyr::all_of(colnames(newCohort)))
      ) |>
      dplyr::compute(name = tmpNewCohort, temporary = FALSE,
                     logPrefix = "CohortConstructor_requireCohortIntersect_union_")
  }

  newCohort <- newCohort |>
    dplyr::compute(name = name, temporary = FALSE,
                   logPrefix = "CohortConstructor_requireCohortIntersect_name_") |>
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

applyCohortRequirement <- function(cdm, newCohort, tmpNewCohort, atFirst, lower_limit, upper_limit, intersectCols, combinations_lower_limit, combinations_upper_limit) {
  mutateExpr <- getMutateFilterExpression(lower_limit, upper_limit, intersectCols)
  if (atFirst) {
    tmpNewCohortFirst <- paste0(tmpNewCohort, "_1")
    newCohortFirst <- newCohort |>
      dplyr::group_by(.data$cohort_definition_id, .data$subject_id) |>
      dplyr::filter(.data$cohort_start_date == base::min(.data$cohort_start_date, na.rm = TRUE)) |>
      dplyr::ungroup() |>
      dplyr::compute(name = tmpNewCohortFirst, temporary = FALSE,
                     logPrefix = "CohortConstructor_applyCohortRequirement_subset_arrange_") |>
      dplyr::mutate(!!!mutateExpr) |>
      dplyr::filter(.data$cc_requirement_sum >= .env$combinations_lower_limit & .data$cc_requirement_sum <= .env$combinations_upper_limit) |>
      dplyr::select(dplyr::all_of(c("cohort_definition_id", "subject_id"))) |>
      dplyr::compute(name = tmpNewCohortFirst, temporary = FALSE,
                     logPrefix = "CohortConstructor_applyCohortRequirement_subset_first_")
    newCohort <- newCohort |>
      dplyr::inner_join(newCohortFirst, by = c("cohort_definition_id", "subject_id")) |>
      dplyr::select(!dplyr::all_of(c(intersectCols))) |>
      dplyr::compute(name = tmpNewCohort, temporary = FALSE,
                     logPrefix = "CohortConstructor_applyCohortRequirement_requirement_first_")
    omopgenerics::dropSourceTable(cdm = cdm, name = tmpNewCohortFirst)
  } else {
    newCohort <- newCohort |>
      dplyr::mutate(!!!mutateExpr) |>
      dplyr::filter(.data$cc_requirement_sum >= .env$combinations_lower_limit & .data$cc_requirement_sum <= .env$combinations_upper_limit) |>
      dplyr::select(!dplyr::all_of(c(intersectCols, "cc_requirement_sum"))) |>
      dplyr::compute(name = tmpNewCohort, temporary = FALSE,
                     logPrefix = "CohortConstructor_applyCohortRequirement_subset_")
  }
  return(newCohort)
}

getMutateFilterExpression <- function(lower_limit, upper_limit, intersectCols) {
  mutateExpr <- NULL
  for (col in intersectCols) {
    mutateExpr <- c(mutateExpr, glue::glue("dplyr::if_else(!is.na(.data${col}) & (.data${col} >= {lower_limit} & .data${col} <= {upper_limit}), 1L, 0L)"))
  }
  mutateExpr <- c(mutateExpr, glue::glue("{paste0('.data$', intersectCols, collapse = ' + ')}"))
  mutateExpr |> rlang::parse_exprs() |> rlang::set_names(c(intersectCols, "cc_requirement_sum"))
}

formatRange <- function(x) {
  x <- unique(x)
  if (length(x) == 1) {
    if (is.infinite(x)) return(paste0("any number of intersections"))
    if (x == 1) return(paste0("1 intersection"))
    return(paste0(x, " intersections"))
  }
  if (is.infinite(x[2])) return(paste0(x[1], " or more intersections"))
  if (x[1] == x[2]) return(paste0(x[1], " intersections"))
  paste0(x[1], " to ", x[2], " intersections")
}

formatCombo <- function(x, n) {
  x <- unique(x)
  if (length(x) == 1) {
    if (is.infinite(x)) return("any of the ")
    if (x == n) return(paste0("all ", n, " "))
    return(paste0(x, " of the "))
  }
  if (is.infinite(x[2])) return(paste0(x[1], " or more of the "))
  paste0(x[1], " to ", x[2], " of the ")
}

intersectCohortAttritionReason <- function(intersections,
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
      "cohorts: ", glue::glue_collapse(targetName, sep = ", ", last = " and "),
      ". Intersection window: ", windowStart, " to ",
      windowEnd, " days relative to ", indexDate
    )
  } else {
    reason <- paste0(
      "Require ", formatRange(intersections),
      " with cohort ", targetName,
      ". Intersection window: ", windowStart, " to ",
      windowEnd, " days relative to ", indexDate
    )
  }
  reason <- completeAttritionReason(reason, censorDate, atFirst)

  return(reason)
}

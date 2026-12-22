#' Collapse cohort entries using a certain gap to concatenate records
#'
#' @description
#' `collapseCohorts()` concatenates cohort records, allowing for some number
#' of days between one finishing and the next starting. Records are only
#' collapsed within the same `cohort_definition_id`, `subject_id`, and
#' `observation_period_id`.
#'
#' @inheritParams cohortDoc
#' @inheritParams cohortIdModifyDoc
#' @inheritParams gapDoc
#' @param reason `r reasonDoc("collapse")`
#' @inheritParams nameDoc
#' @inheritParams softValidationDoc
#'
#' @export
#'
#' @return A `cohort_table` object stored in the `cdm` under `name`, with
#'   cohort records collapsed for the specified `cohortId` and attrition
#'   updated. Extra columns from the input `cohort` are dropped, and
#'   cohorts not in `cohortId` are kept unchanged. If no valid
#'   `cohortId` is supplied, a warning is issued and the entry cohort is
#'   returned unchanged.
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#' # collapse just cohort 1, with a gap of 7 days
#' cdm$cohort1 <- cdm$cohort1 |>
#'   collapseCohorts(cohortId = 1, gap = 7)
#'
#' # collapse both cohorts with a gap of 1 year, and change table name
#' cdm$collapsed_cohort <- cdm$cohort1 |>
#'   collapseCohorts(gap = 365, name = "collapsed_cohort")
#'}
collapseCohorts <- function(cohort,
                            cohortId = NULL,
                            gap = 0,
                            reason = "Collapse cohort with a gap of {gap} days.",
                            name = tableName(cohort),
                            .softValidation = FALSE) {
  # input validation
  cohort <- omopgenerics::validateCohortArgument(cohort, dropExtraColumns = TRUE)
  name <- validateNameArgumentInternal(missing(name), name, tableName(cohort))
  cdm <- omopgenerics::validateCdmArgument(omopgenerics::cdmReference(cohort))
  cohortId <- omopgenerics::validateCohortIdArgument({{cohortId}}, cohort, validation = "warning")
  omopgenerics::assertNumeric(gap, integerish = TRUE, min = 0, length = 1)
  reason <- validateReason(reason = reason, len = 1, gap = gap)
  ids <- settings(cohort)$cohort_definition_id
  omopgenerics::assertLogical(.softValidation)

  if (length(cohortId) == 0) {
    cli::cli_warn("Returning entry cohort as `cohortId` is not valid.")
    # return entry cohort as cohortId is used to modify not subset
    cdm[[name]] <- cohort |> dplyr::compute(name = name, temporary = FALSE)
    return(cdm[[name]])
  }

  # temp tables
  tablePrefix <- omopgenerics::tmpPrefix()
  tmpNewCohort <- omopgenerics::uniqueTableName(tablePrefix)
  tmpUnchanged <- omopgenerics::uniqueTableName(tablePrefix)
  cdm <- filterCohortInternal(cdm, cohort, cohortId, tmpNewCohort, tmpUnchanged)
  newCohort <- cdm[[tmpNewCohort]] |>
    dplyr::select(dplyr::all_of(omopgenerics::cohortColumns("cohort")))

  if (gap == Inf) {
    newCohort <- newCohort |>
      getObservationPeriodId(name = tmpNewCohort) |>
      joinAll(by = c(
        "cohort_definition_id",
        "subject_id",
        "observation_period_id"
      )) |>
      dplyr::select(!"observation_period_id")
  } else if (gap >= 0) {
    newCohort <- newCohort |>
      getObservationPeriodId(name = tmpNewCohort) |>
      joinOverlap(
        name = tmpNewCohort,
        gap = gap,
        by = c(
          "cohort_definition_id",
          "subject_id",
          "observation_period_id"
        )
      ) |>
      dplyr::select(!"observation_period_id")
  }

  if (isTRUE(needsIdFilter(cohort = cohort, cohortId = cohortId))) {
    newCohort <- cdm[[tmpUnchanged]] |>
      dplyr::select(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
      dplyr::union_all(newCohort)
  }

  newCohort <- newCohort |>
    dplyr::compute(name = name, temporary = FALSE,
                   logPrefix = "CohortConstructor_collapseCohorts_name_") |>
    omopgenerics::newCohortTable(.softValidation = .softValidation) |>
    omopgenerics::recordCohortAttrition(
      reason = reason,
      cohortId = cohortId)

  omopgenerics::dropSourceTable(cdm = cdm, name = dplyr::starts_with(tablePrefix))

  useIndexes <- getOption("CohortConstructor.use_indexes")
  if (!isFALSE(useIndexes)) {
    addIndex(
      cohort = newCohort,
      cols = c("subject_id", "cohort_start_date")
    )
  }

  return(newCohort)
}

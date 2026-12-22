
#' Filter cohorts to keep only records for those with a minimum amount of subjects
#'
#' @description
#' `requireMinCohortCount()` filters an existing cohort table, keeping only
#' records from cohorts with a minimum number of individuals. Only cohorts
#' specified in `cohortId` are evaluated against `minCohortCount` using
#' `cohortCount()`; cohorts with fewer `number_subjects` are dropped, and
#' `updateSettings` controls whether attrition is recorded or dropped cohorts
#' are removed from the cohort table attributes.
#'
#' @inheritParams cohortDoc
#' @inheritParams cohortIdModifyDoc
#' @inheritParams nameDoc
#' @param minCohortCount The minimum count of subjects (a single integer) for a
#' cohort to be included. Cohorts in `cohortId` with fewer `number_subjects` are
#' dropped.
#' @param updateSettings A logical value indicating how dropped cohorts are
#' handled in the cohort table attributes (default `FALSE`). If `TRUE`, dropped
#' cohorts are removed from settings, attrition, counts, and codelist. If
#' `FALSE`, these attributes are retained and attrition is recorded with
#' `reason` for the evaluated cohorts.
#' @param reason `r reasonDoc("min_cohort_count")`
#'
#' @return A `cohort_table` object in the CDM reference (stored under `name`)
#'   containing the retained cohort records, with attributes updated
#'   according to `updateSettings`. Indexes on `subject_id` and
#'   `cohort_start_date` are added unless
#'   `options(CohortConstructor.use_indexes = FALSE)`. If `cohortId` is
#'   empty, a warning is emitted and the entry cohort is returned.
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#'
#' cdm$cohort1 |>
#' requireMinCohortCount(5)
#' }
requireMinCohortCount <- function(cohort,
                                  minCohortCount,
                                  cohortId = NULL,
                                  updateSettings = FALSE,
                                  reason = "Fewer than minimum cohort count of {minCohortCount}",
                                  name = tableName(cohort)){
  # checks
  name <- validateNameArgumentInternal(missing(name), name, tableName(cohort))
  cohort <- omopgenerics::validateCohortArgument(cohort)
  cdm <- omopgenerics::validateCdmArgument(omopgenerics::cdmReference(cohort))
  cohortId <- omopgenerics::validateCohortIdArgument({{cohortId}}, cohort, validation = "warning")
  minCohortCount <- validateN(minCohortCount)
  reason <- validateReason(reason = reason, len = 1, minCohortCount = minCohortCount)

  if (length(cohortId) == 0) {
    cli::cli_warn("Returning entry cohort as `cohortId` is not valid.")
    # return entry cohort as cohortId is used to modify not subset
    cdm[[name]] <- cohort |> dplyr::compute(name = name, temporary = FALSE,
                                            logPrefix = "CohortConstructor_requireMinCohortCount_entry_")
    return(cdm[[name]])
  }

  cohortsToDrop <- cohortCount(cohort) |>
    dplyr::filter(.data$cohort_definition_id %in% cohortId,
                  .data$number_subjects < minCohortCount) |>
    dplyr::pull("cohort_definition_id")


  if(length(cohortsToDrop) > 0){
    cohort <- cohort |>
      dplyr::filter(!.data$cohort_definition_id %in% {{cohortsToDrop}})
  }

  if (!updateSettings) {
    cdm[[name]] <- cohort |>
      dplyr::compute(temporary = FALSE, name = name,
                     logPrefix = "CohortConstructor_requireMinCohortCount_fewer_") |>
      omopgenerics::recordCohortAttrition(
        reason = reason,
        cohortId = cohortId
      )
  } else {
    cdm[[name]] <- cohort |>
      dplyr::compute(temporary = FALSE, name = name,
                     logPrefix = "CohortConstructor_requireMinCohortCount_fewer_") |>
      omopgenerics::newCohortTable(
        cohortSetRef = settings(cohort) |> dplyr::filter(!.data$cohort_definition_id %in% .env$cohortsToDrop),
        cohortAttritionRef = attrition(cohort) |> dplyr::filter(!.data$cohort_definition_id %in% .env$cohortsToDrop),
        cohortCodelistRef = attr(cohort, "cohort_codelist") |> dplyr::filter(!.data$cohort_definition_id %in% .env$cohortsToDrop),
        .softValidation = TRUE
      )
  }


  useIndexes <- getOption("CohortConstructor.use_indexes")
  if (!isFALSE(useIndexes)) {
    addIndex(
      cohort = cdm[[name]],
      cols = c("subject_id", "cohort_start_date")
    )
  }

  cdm[[name]]
}

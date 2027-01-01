#' Sample a cohort table for a given number of individuals
#'
#' @description
#' `sampleCohorts()` samples an existing cohort table for a given number of
#' people. All records of these individuals are preserved.
#'
#' @inheritParams cohortDoc
#' @inheritParams cohortIdModifyDoc
#' @inheritParams nameDoc
#' @param n A single integer specifying the number of people to be sampled.
#' @param independent A logical value of length 1 (default `TRUE`). If `TRUE`,
#' cohorts are sampled independently with each cohort randomly sampled for `n`
#' individuals. If `FALSE`, cohorts are jointly sampled for `n` individuals
#' across the selected cohorts.
#' @inheritParams softValidationDoc
#'
#' @return A `cohort_table` object with the specified cohorts sampled and
#'   cohort attrition recorded, or the entry cohort unchanged if
#'   `cohortId` is invalid or all specified cohorts have `n` or fewer
#'   individuals.
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#'
#' cdm$cohort2 |> sampleCohorts(cohortId = 1, n = 10)
#' }
sampleCohorts <- function(cohort,
                          n,
                          independent = TRUE,
                          cohortId = NULL,
                          name = tableName(cohort),
                          .softValidation = FALSE) {
  # checks
  name <- validateNameArgumentInternal(missing(name), name, tableName(cohort))
  cohort <- omopgenerics::validateCohortArgument(cohort)
  cdm <- omopgenerics::validateCdmArgument(omopgenerics::cdmReference(cohort))
  cohortId <- omopgenerics::validateCohortIdArgument({{cohortId}}, cohort, validation = "warning")
  n <- validateN(n)
  omopgenerics::assertLogical(independent, length = 1)
  omopgenerics::assertLogical(.softValidation, length = 1)

  if (length(cohortId) == 0) {
    cli::cli_warn("Returning entry cohort as `cohortId` is not valid.")
    # return entry cohort as cohortId is used to modify not subset
    cdm[[name]] <- cohort |> dplyr::compute(name = name, temporary = FALSE,
                                            logPrefix = "CohortConstructor_sampleCohorts_entry_")
    addIndex(
      cohort = cdm[[name]],
      cols = c("subject_id", "cohort_start_date")
    )
    return(cdm[[name]])
  }

  cohortToCheck <- cohort
  if (isTRUE(needsIdFilter(cohort = cohort, cohortId = cohortId))) {
    cohortToCheck <- cohortToCheck |>
      dplyr::filter(.data$cohort_definition_id %in% .env$cohortId)
  }

  if (all(cohortToCheck |>
          dplyr::distinct(.data$cohort_definition_id, .data$subject_id) |>
          dplyr::group_by(.data$cohort_definition_id) |>
          dplyr::tally() |>
          dplyr::pull() <= n)) {
    cli::cli_inform("Returning entry cohort as the size of the cohorts to be sampled is equal or smaller than `n`.")
    # return entry cohort as cohortId is used to modify not subset
    cdm[[name]] <- cohort |> dplyr::compute(name = name, temporary = FALSE,
                                            logPrefix = "CohortConstructor_sampleCohorts_return_")
    addIndex(
      cohort = cdm[[name]],
      cols = c("subject_id", "cohort_start_date")
    )
    return(cdm[[name]])
  }

  # temp tables
  tablePrefix <- omopgenerics::tmpPrefix()
  tmpNewCohort <- omopgenerics::uniqueTableName(tablePrefix)
  tmpUnchanged <- omopgenerics::uniqueTableName(tablePrefix)
  cdm <- filterCohortInternal(cdm, cohort, cohortId, tmpNewCohort, tmpUnchanged)
  newCohort <- cdm[[tmpNewCohort]]

  if (isTRUE(independent)) {
    newCohort <- newCohort |>
      dplyr::group_by(.data$cohort_definition_id) |>
      dplyr::select("subject_id", "cohort_definition_id") |>
      dplyr::distinct() |>
      dplyr::slice_sample(n = n) |>
      dplyr::ungroup() |>
      dplyr::left_join(cohort, by = c("subject_id", "cohort_definition_id")) |>
      dplyr::relocate(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
      dplyr::compute(
        name = tmpNewCohort, temporary = FALSE,
        logPrefix = "CohortConstructor_sampleCohorts_sample_"
      )
  } else {
    newCohort <- newCohort |>
      dplyr::select("subject_id") |>
      dplyr::distinct() |>
      dplyr::slice_sample(n = n) |>
      dplyr::left_join(cohort, by = c("subject_id")) |>
      dplyr::relocate(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
      dplyr::compute(
        name = tmpNewCohort, temporary = FALSE,
        logPrefix = "CohortConstructor_sampleCohorts_sample_"
      )
    newCohort <- newCohort |>
      omopgenerics::newCohortTable(.softValidation = TRUE)
  }

  if (isTRUE(needsIdFilter(cohort, cohortId))) {
    newCohort <- newCohort |>
      # join non modified cohorts
      dplyr::union_all(cdm[[tmpUnchanged]]) |>
      dplyr::compute(
        name = tmpNewCohort, temporary = FALSE,
        logPrefix = "CohortConstructor_sampleCohorts_union_"
      )
  }

  newCohort <- newCohort |>
    dplyr::compute(
      name = name, temporary = FALSE,
      logPrefix = "CohortConstructor_sampleCohorts_name_"
    ) |>
    omopgenerics::newCohortTable(.softValidation = .softValidation) |>
    omopgenerics::recordCohortAttrition(
      reason = paste0("Sample ", n, " individuals"),
      cohortId = cohortId
    )

  omopgenerics::dropSourceTable(cdm = cdm, name = dplyr::starts_with(tablePrefix))

  addIndex(
    cohort = newCohort,
    cols = c("subject_id", "cohort_start_date")
  )

  return(newCohort)
}

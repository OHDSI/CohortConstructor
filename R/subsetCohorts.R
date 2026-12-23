#' Generate a cohort table keeping a subset of cohorts
#'
#' @description
#' `subsetCohorts()` filters an existing cohort table, keeping only the
#' records from cohorts that are specified. If `negate` is `TRUE`, it instead
#' excludes the specified cohorts and keeps all remaining ones.
#'
#' @inheritParams cohortDoc
#' @inheritParams cohortIdSubsetDoc
#' @inheritParams nameDoc
#' @param negate `TRUE` or `FALSE`. If `TRUE`, the  cohorts specified in
#' `cohortId` are excluded and the remaining cohorts are kept. If `FALSE`, the
#' cohorts specified in `cohortId` are retained and the remaining cohorts
#' are dropped.
#'
#' @return A cohort table containing only the cohorts specified in `cohortId`,
#'   or all other cohorts when `negate` is `TRUE`. If no valid
#'   `cohortId` is supplied, a warning is issued and an empty cohort
#'   table is returned.
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#'
#' cdm$cohort1 |>
#'   subsetCohorts(cohortId = 1)
#' }
subsetCohorts <- function(cohort,
                          cohortId,
                          name = tableName(cohort),
                          negate = FALSE) {
  # checks
  cohort <- omopgenerics::validateCohortArgument(cohort)
  if (rlang::quo_is_missing(rlang::enquo(cohortId))) {
    cli::cli_abort(c(x = "{.arg cohortId} is absent but must be supplied."))
  }
  name <- validateNameArgumentInternal(missing(name), name, tableName(cohort))
  cdm <- omopgenerics::validateCdmArgument(omopgenerics::cdmReference(cohort))
  cohortId <- omopgenerics::validateCohortIdArgument({{cohortId}}, cohort, validation = "warning")
  omopgenerics::assertLogical(negate, length = 1)

  if (length(cohortId) == 0) {
    cli::cli_warn("Returning empty cohort as `cohortId` is not valid.")
    cdm <- omopgenerics::emptyCohortTable(cdm = cdm, name = name)
    return(cdm[[name]])
  }

  allCohortIds <- settings(cohort)$cohort_definition_id
  keepAll <- isFALSE(negate) && all(allCohortIds %in% cohortId)

  if (keepAll) {
    if (isTRUE(name == tableName(cohort))) {
      return(cohort)
    }
    cdm[[name]] <- cohort |>
      dplyr::compute(
        name = name,
        temporary = FALSE,
        logPrefix = "CohortConstructor_subsetCohorts_copy_"
      ) |>
      omopgenerics::newCohortTable(
        cohortSetRef = attr(cohort, "cohort_set"),
        cohortAttritionRef = attr(cohort, "cohort_attrition"),
        cohortCodelistRef = attr(cohort, "cohort_codelist"),
        .softValidation = TRUE
      )
  } else if (isFALSE(negate)) {
    cdm[[name]] <- cohort |>
      dplyr::filter(.data$cohort_definition_id %in% .env$cohortId) |>
      dplyr::compute(
        name = name,
        temporary = FALSE,
        logPrefix = "CohortConstructor_subsetCohorts_filter_"
      ) |>
      omopgenerics::newCohortTable(
        cohortSetRef = attr(cohort, "cohort_set") |>
          dplyr::filter(.data$cohort_definition_id %in% .env$cohortId),
        cohortAttritionRef = attr(cohort, "cohort_attrition") |>
          dplyr::filter(.data$cohort_definition_id %in% .env$cohortId),
        cohortCodelistRef = attr(cohort, "cohort_codelist") |>
          dplyr::filter(.data$cohort_definition_id %in% .env$cohortId),
        .softValidation = TRUE
      )
  } else {
    cdm[[name]] <- cohort |>
      dplyr::filter(!.data$cohort_definition_id %in% .env$cohortId) |>
      dplyr::compute(
        name = name,
        temporary = FALSE,
        logPrefix = "CohortConstructor_subsetCohorts_filter_"
      )

    cdm[[name]] <- cdm[[name]] |>
      omopgenerics::newCohortTable(
        cohortSetRef = attr(cohort, "cohort_set") |>
          dplyr::filter(!.data$cohort_definition_id %in% .env$cohortId),
        cohortAttritionRef = attr(cohort, "cohort_attrition") |>
          dplyr::filter(!.data$cohort_definition_id %in% .env$cohortId),
        cohortCodelistRef = attr(cohort, "cohort_codelist") |>
          dplyr::filter(!.data$cohort_definition_id %in% .env$cohortId),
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

  return(cdm[[name]])
}

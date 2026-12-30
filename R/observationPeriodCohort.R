#' Create a cohort from observation periods
#'
#' @description
#' `observationPeriodCohort()` creates a single cohort table containing all
#' observation periods in `cdm$observation_period` as separate cohort entries.
#' Each entry starts on `observation_period_start_date` and ends on
#' `observation_period_end_date`, optionally trimmed to `dateRange`.
#'
#' @inheritParams cdmDoc
#' @inheritParams nameDoc
#' @param dateRange A `Date` vector of length 2 giving the lower and upper
#'   bounds to which cohort dates are trimmed (use `NA` for an unbounded side).
#'   Defaults to `as.Date(c(NA, NA))` (no trimming).
#' @param cohortName Name of the created cohort. Defaults to
#'   `"observation_period"`.
#' @param reason `r reasonDoc("observation period")`
#'
#' @return A cohort table (a `cohort_table` object) stored in `cdm` under `name`.
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#'
#' cdm <- mockCohortConstructor()
#'
#' cdm$obs_cohort <- observationPeriodCohort(
#'   cdm = cdm,
#'   name = "obs_cohort",
#'   dateRange = as.Date(c("2015-01-01", "2020-12-31"))
#' )
#' }
observationPeriodCohort <- function(
    cdm,
    name,
    dateRange = as.Date(c(NA, NA)),
    cohortName = "observation_period",
    reason = "Observation period"
) {
  cdm <- omopgenerics::validateCdmArgument(cdm = cdm)
  name <- omopgenerics::validateNameArgument(
    name = name,
    cdm = cdm,
    validation = "warning"
  )
  dateRange <- validateDateRange(dateRange)
  omopgenerics::assertCharacter(cohortName, length = 1)
  reason <- validateReason(reason = reason, len = 1)

  cli::cli_inform(c("i" = "Building observation period cohort"))

  cohort <- cdm$observation_period |>
    dplyr::filter(
      !is.na(.data$observation_period_start_date),
      !is.na(.data$observation_period_end_date)
    ) |>
    dplyr::transmute(
      "cohort_definition_id" = 1L,
      "subject_id" = .data$person_id,
      "cohort_start_date" = .data$observation_period_start_date,
      "cohort_end_date" = .data$observation_period_end_date
    )

  if (!is.na(dateRange[1])) {
    minDate <- dateRange[1]
    cohort <- cohort |>
      dplyr::mutate(
        "cohort_start_date" = dplyr::if_else(
          .data$cohort_start_date < !!minDate,
          !!minDate,
          .data$cohort_start_date
        )
      )
  }

  if (!is.na(dateRange[2])) {
    maxDate <- dateRange[2]
    cohort <- cohort |>
      dplyr::mutate(
        "cohort_end_date" = dplyr::if_else(
          .data$cohort_end_date > !!maxDate,
          !!maxDate,
          .data$cohort_end_date
        )
      )
  }

  cohort <- cohort |>
    dplyr::filter(.data$cohort_start_date <= .data$cohort_end_date) |>
    dplyr::compute(
      name = name,
      temporary = FALSE,
      logPrefix = "CohortConstructor_observationPeriodCohort_"
    )

  counts <- cohort |>
    dplyr::summarise(
      number_records = as.integer(dplyr::n()),
      number_subjects = as.integer(dplyr::n_distinct(.data$subject_id))
    ) |>
    dplyr::collect()

  cohortSetRef <- dplyr::tibble(
    cohort_definition_id = 1L,
    cohort_name = cohortName,
    start_date = dateRange[1],
    end_date = dateRange[2]
  )

  cohortAttritionRef <- dplyr::tibble(
    cohort_definition_id = 1L,
    number_records = dplyr::coalesce(as.integer(counts$number_records), 0L),
    number_subjects = dplyr::coalesce(as.integer(counts$number_subjects), 0L),
    reason_id = 1L,
    reason = reason,
    excluded_records = 0L,
    excluded_subjects = 0L
  )

  cdm[[name]] <- cohort |>
    omopgenerics::newCohortTable(
      cohortSetRef = cohortSetRef,
      cohortAttritionRef = cohortAttritionRef,
      cohortCodelistRef = NULL,
      .softValidation = TRUE
    )

  addIndex(
    cohort = cdm[[name]],
    cols = c("subject_id", "cohort_start_date")
  )

  cli::cli_inform(c("v" = "Observation period cohort created"))
  return(cdm[[name]])
}

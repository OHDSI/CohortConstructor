#' Require cohort entries last for a certain number of days
#'
#' @description
#' `requireDuration()` filters cohort records, keeping only those which last
#' for the specified amount of days. Same-day entry and exit counts as one
#' day, and duration is measured inclusively between `cohort_start_date` and
#' `cohort_end_date`.
#'
#' @inheritParams cohortDoc
#' @param daysInCohort Number of days cohort entries must last. Can be a vector
#' of length two if a range, or a vector of length one if a specific number
#' of days. Note, cohort entry and exit on the same day counts as one day in
#' the cohort. So if, for example, you wish to require individuals are in the
#' cohort for at least one night then set daysInCohort to c(2, Inf). Meanwhile,
#' if set to c(30, 90) then only cohort entries that are 30 days or more
#' longer and shorter or equal to 90 days will be kept.
#' @inheritParams cohortIdModifyDoc
#' @param reason `r reasonDoc("duration")`
#' @inheritParams nameDoc
#' @inheritParams softValidationDoc
#'
#' @return The cohort table with any cohort entries that last less or more than
#' the required duration dropped
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#' cdm$cohort1 |>
#'   requireDuration(daysInCohort = c(2, Inf))
#' }
requireDuration <- function(cohort,
                            daysInCohort,
                            cohortId = NULL,
                            reason = "Keep records with duration {daysInCohort[1]} to {daysInCohort[2]} days",
                            name = tableName(cohort),
                            .softValidation = FALSE) {
  # input check
  name <- validateNameArgumentInternal(missing(name), name, tableName(cohort))
  cohort <- omopgenerics::validateCohortArgument(cohort)
  cdm <- omopgenerics::validateCdmArgument(omopgenerics::cdmReference(cohort))
  cohortId <- omopgenerics::validateCohortIdArgument({{cohortId}}, cohort, validation = "warning")
  daysInCohort <- validateDaysInCohort(daysInCohort)
  omopgenerics::assertLogical(.softValidation, length = 1)

  # prepare reason
  reason <- validateReason(
    reason = reason,
    len = 1,
    daysInCohort = daysInCohort
  )

  # apply requirements
  requireInternal(
    cohort = cohort,
    cohortId = cohortId,
    atFirst = FALSE,
    params = list(
      add_type = "duration",
      colname = omopgenerics::uniqueId(exclude = colnames(cohort)),
      remove_column = TRUE,
      filter_type = "range",
      range_min = daysInCohort[1] - 1L,
      range_max = daysInCohort[2] - 1L
    ),
    reason = reason,
    name = name,
    .softValidation = .softValidation
  )
}

#' Trim cohort dates to be within a certain interval of days
#'
#' @description
#' `trimDuration()` resets the cohort start and end dates relative to the
#' original cohort start date, trimming entries to the specified range of days
#' and dropping records whose trimmed start date falls after their end date.
#' It also records the change in cohort attrition.
#'
#' @inheritParams cohortDoc
#' @param daysInCohort Length-2 integer or numeric vector giving the minimum
#' and maximum number of days in the cohort relative to the current cohort
#' start date. Cohort entries are trimmed to these bounds (use `Inf` for the
#' upper bound to avoid trimming the end date). Note that cohort entry and
#' exit on the same day counts as one day in the cohort. Set the lower bound
#' to 1 to keep the cohort start date unchanged.
#' @inheritParams cohortIdModifyDoc
#' @param reason `r reasonDoc("duration")`
#' @inheritParams nameDoc
#' @inheritParams softValidationDoc
#'
#' @return A `cohort_table` object with cohort dates trimmed to the specified
#' day range and any entries with `cohort_start_date > cohort_end_date` dropped.
#' Cohort attrition is updated.
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#'
#' cdm$cohort1 |>
#'   requireDuration(daysInCohort = c(2, Inf))
#' }
trimDuration <- function(cohort,
                         daysInCohort,
                         cohortId = NULL,
                         reason = "Trim records to {daysInCohort[1]} to {daysInCohort[2]} days following entry",
                         name = tableName(cohort),
                         .softValidation = FALSE) {

  name <- validateNameArgumentInternal(missing(name), name, tableName(cohort))
  cohort <- omopgenerics::validateCohortArgument(cohort)
  cdm <- omopgenerics::validateCdmArgument(omopgenerics::cdmReference(cohort))
  cohortId <- omopgenerics::validateCohortIdArgument({{cohortId}}, cohort, validation = "warning")
  daysInCohort <- validateDaysInCohort(daysInCohort)
  reason <- validateReason(reason = reason, len = 1, daysInCohort = daysInCohort)
  omopgenerics::assertLogical(.softValidation, length = 1)

  newCol <- omopgenerics::uniqueTableName()

  IdFilter <- needsIdFilter(cohort, cohortId)

  # we consider same day entry and exit to count as one day
  if (daysInCohort[1] > 1) {
    daysStart <- daysInCohort[1] - 1L
    qs <- "as.Date(clock::add_days(x = .data$cohort_start_date, n = .env$daysStart))"
    if (isTRUE(IdFilter)) {
      qs <- paste0("dplyr::if_else(.data$cohort_definition_id %in% .env$cohortId, ", qs, ", .data$cohort_start_date)")
    }
    qs <- rlang::set_names(x = qs, nm = "cohort_start_date")
  } else {
    qs <- character()
  }

  if (!is.infinite(daysInCohort[2])) {
    daysEnd <- daysInCohort[2] - 1L
    qe <- "pmin(.data$cohort_end_date, as.Date(clock::add_days(x = .data$cohort_start_date, n = .env$daysEnd)), na.rm = TRUE)"
    if (isTRUE(IdFilter)) {
      qe <- paste0("dplyr::if_else(.data$cohort_definition_id %in% .env$cohortId, ", qe, ", .data$cohort_end_date)")
    }
    qe <- rlang::set_names(x = qe, nm = "cohort_end_date")
  } else {
    qe <- character()
  }

  q <- c(qe, qs) |>
    rlang::parse_exprs()

  cohort <- cohort |>
    dplyr::mutate(!!!q) |>
    dplyr::filter(.data$cohort_start_date <= .data$cohort_end_date) |>
    dplyr::compute(name = name, logPrefix = "CohortConstructor_trimDuration_") |>
    omopgenerics::recordCohortAttrition(
      reason = reason,
      cohortId = cohortId
    ) |>
    omopgenerics::newCohortTable(.softValidation = .softValidation)

  addIndex(cohort = cohort, cols = c("subject_id", "cohort_start_date"))

  cohort
}

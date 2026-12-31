#' Create cohorts from observation periods
#'
#' @description
#' `observationPeriodCohort()` creates cohorts based on observation periods
#' in `cdm$observation_period`. Each entry starts on
#' `observation_period_start_date + minPriorObservation` (from
#' `dateRange[1]` onwards) and ends on `observation_period_end_date`
#' (or, if earlier, `dateRange[2]` when given).
#'
#' @inheritParams cdmDoc
#' @inheritParams nameDoc
#' @param dateRange A `Date` vector of length 2 giving the lower and upper
#'  bounds to which cohort dates are trimmed (use `NA` for an unbounded side).
#' @param minPriorObservation A numeric vector giving the minimum number of days
#' of prior observation required (counted from `observation_period_start_date`)
#' after which patients enter the cohort. If multiple values are given, one
#' cohort is created for each.
#' @param cohortName Names of the created cohorts. Accepts a glue pattern using
#'   `{min_prior_observation}` (or `{minPriorObservation}`), or a character
#'   vector with one name per value in `minPriorObservation`.
#' @param reason `r reasonDoc("observation_period")`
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
#'   dateRange = as.Date(c("2015-01-01", "2020-12-31")),
#'   minPriorObservation = c(0, 365)
#' )
#' }
observationPeriodCohort <- function(
    cdm,
    name,
    dateRange = as.Date(c(NA, NA)),
    minPriorObservation = 0L,
    cohortName = "observation_period_{min_prior_observation}",
    reason = "Observation period ({startDate} to {endDate}), min prior observation: {minPriorObservation} days"
) {
  cdm <- omopgenerics::validateCdmArgument(cdm = cdm)
  name <- omopgenerics::validateNameArgument(
    name = name,
    cdm = cdm,
    validation = "warning"
  )
  dateRange <- validateDateRange(dateRange)
  omopgenerics::assertNumeric(
    minPriorObservation,
    integerish = TRUE,
    min = 0,
    na = FALSE,
    null = FALSE
  )
  if (length(minPriorObservation) == 0) {
    cli::cli_abort("`minPriorObservation` must have length >= 1.")
  }
  minPriorObservation <- as.integer(minPriorObservation)
  omopgenerics::assertCharacter(cohortName)
  cohortName <- evalObsCohortName(cohortName, minPriorObservation)

  startDateLabel <- if (is.na(dateRange[1])) "any" else as.character(dateRange[1])
  endDateLabel <- if (is.na(dateRange[2])) "any" else as.character(dateRange[2])

  tablePrefix <- omopgenerics::tmpPrefix()
  tmpBase <- omopgenerics::uniqueTableName(tablePrefix)

  cli::cli_inform(c("i" = "Building observation period cohort"))

  obsPop <- cdm$observation_period |>
    dplyr::filter(
      !is.na(.data$observation_period_start_date),
      !is.na(.data$observation_period_end_date)
    ) |>
    dplyr::transmute(
      "subject_id" = .data$person_id,
      "observation_period_start_date" = .data$observation_period_start_date,
      "cohort_end_date" = .data$observation_period_end_date
    )

  if (!is.na(dateRange[2])) {
    maxDate <- dateRange[2]
    obsPop <- obsPop |>
      dplyr::mutate(
        "cohort_end_date" = dplyr::if_else(
          .data$cohort_end_date > !!maxDate,
          !!maxDate,
          .data$cohort_end_date
        )
      )
  }

  obsPop <- obsPop |>
    dplyr::compute(
      name = tmpBase,
      temporary = FALSE,
      logPrefix = "CohortConstructor_observationPeriodCohort_start_"
    )

  set <- list()
  cohorts <- list()
  reasons <- character()

  for (k in seq_along(minPriorObservation)) {
    priorObs <- minPriorObservation[k]
    nm <- cohortName[k]
    id <- as.integer(k)

    reasons <- c(
      reasons,
      validateReason(
        reason = reason,
        len = 1,
        startDate = startDateLabel,
        endDate = endDateLabel,
        minPriorObservation = priorObs
      )
    )

    set[[k]] <- dplyr::tibble(
      cohort_definition_id = id,
      cohort_name = nm,
      start_date = dateRange[1],
      end_date = dateRange[2],
      min_prior_observation = priorObs
    )

    x <- if (priorObs == 0L) {
      obsPop |>
        dplyr::mutate("cohort_start_date" = .data$observation_period_start_date)
    } else {
      obsPop |>
        dplyr::mutate(
          "cohort_start_date" = as.Date(
            clock::add_days(.data$observation_period_start_date, !!priorObs)
          )
        )
    }

    if (!is.na(dateRange[1])) {
      minDate <- dateRange[1]
      x <- x |>
        dplyr::mutate(
          "cohort_start_date" = dplyr::if_else(
            .data$cohort_start_date < !!minDate,
            !!minDate,
            .data$cohort_start_date
          )
        )
    }

    cohorts[[k]] <- x |>
      dplyr::filter(.data$cohort_start_date <= .data$cohort_end_date) |>
      dplyr::transmute(
        "cohort_definition_id" = !!id,
        "subject_id" = .data$subject_id,
        "cohort_start_date" = .data$cohort_start_date,
        "cohort_end_date" = .data$cohort_end_date
      )
  }

  combined <- purrr::reduce(cohorts, dplyr::union_all) |>
    dplyr::compute(
      name = name,
      temporary = FALSE,
      logPrefix = "CohortConstructor_observationPeriodCohort_"
    )

  counts <- combined |>
    dplyr::group_by(.data$cohort_definition_id) |>
    dplyr::summarise(
      number_records = as.integer(dplyr::n()),
      number_subjects = as.integer(dplyr::n_distinct(.data$subject_id)),
      .groups = "drop"
    ) |>
    dplyr::collect() |>
    dplyr::mutate(
      cohort_definition_id = as.integer(.data$cohort_definition_id)
    )

  cohortAttritionRef <- dplyr::tibble(
    cohort_definition_id = seq_along(minPriorObservation),
    reason_id = 1L,
    reason = reasons
  ) |>
    dplyr::left_join(counts, by = "cohort_definition_id") |>
    dplyr::mutate(
      number_records = dplyr::coalesce(as.integer(.data$number_records), 0L),
      number_subjects = dplyr::coalesce(as.integer(.data$number_subjects), 0L),
      excluded_records = 0L,
      excluded_subjects = 0L
    ) |>
    dplyr::select(
      "cohort_definition_id",
      "number_records",
      "number_subjects",
      "reason_id",
      "reason",
      "excluded_records",
      "excluded_subjects"
    )

  cdm[[name]] <- combined |>
    omopgenerics::newCohortTable(
      cohortSetRef = dplyr::bind_rows(set),
      cohortAttritionRef = cohortAttritionRef,
      cohortCodelistRef = NULL,
      .softValidation = TRUE
    )

  omopgenerics::dropSourceTable(
    cdm = cdm,
    name = dplyr::starts_with(tablePrefix)
  )

  addIndex(
    cohort = cdm[[name]],
    cols = c("subject_id", "cohort_start_date")
  )

  cli::cli_inform(c("v" = "Observation period cohort created"))
  return(cdm[[name]])
}

evalObsCohortName <- function(cohortName, minPriorObservation, call = parent.frame()) {
  cohortName <- cohortName |>
    stringr::str_replace_all(
      pattern = "\\{minPriorObservation\\}",
      replacement = "\\{min_prior_observation\\}"
    ) |>
    purrr::map(\(x) {
      glue::glue(
        x,
        min_prior_observation = minPriorObservation
      )
    }) |>
    unlist() |>
    as.character()

  if (length(cohortName) != length(minPriorObservation)) {
    cli::cli_abort(
      c(x = "`cohortName` must have length 1 (with glue placeholders) or match the length of `minPriorObservation`."),
      call = call
    )
  }
  if (anyDuplicated(cohortName) > 0) {
    cli::cli_abort(
      c(x = "Generated `cohortName` values must be unique (check for duplicate `minPriorObservation` entries)."),
      call = call
    )
  }
  return(cohortName)
}

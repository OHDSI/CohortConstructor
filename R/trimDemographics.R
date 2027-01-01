#' Trim cohort on age
#'
#' @description
#' `trimAge()` resets the cohort start and end dates and filters records so that
#' the specified age range criteria are satisfied.
#'
#' @inheritParams trimDemographics
#' @param ageUnit Unit for `ageRange`: either `"years"` (default) or `"days"`.
#'   Only a single unit is allowed.
#' @param reason `r reasonDoc("age")`
#' @inheritParams softValidationDoc
#'
#' @return A `cohort_table` with trimmed `cohort_start_date` and
#'   `cohort_end_date` containing only records satisfying the age
#'   requirement, along with updated cohort settings and attrition. If
#'   `cohortId` is invalid or empty, a warning is issued and an empty
#'   `cohort_table` is returned.
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#'
#' cdm$cohort1 |>
#'   trimAge(ageRange = list(c(18, 65)))
#' }
trimAge <- function(cohort,
                    ageRange,
                    ageUnit = "years",
                    cohortId = NULL,
                    reason = "Age requirement: {minAge} to {maxAge} {ageUnit}",
                    name = tableName(cohort),
                    .softValidation = FALSE) {
  if (is.null(ageRange)) {
    cli::cli_abort("`ageRange` cannot be `NULL`.")
  }
  trimDemographicsInternal(
    cohort = cohort,
    cohortId = {{cohortId}},
    ageRange = ageRange,
    ageUnit = ageUnit,
    sex = NULL,
    minPriorObservation = NULL,
    minFutureObservation = NULL,
    missingName = missing(name),
    name = name,
    reason = reason,
    .softValidation = .softValidation
  )
}

#' Trim cohort on prior observation
#'
#' @description
#' `trimPriorObservation()` resets the cohort start date and filters records so
#' that the specified minimum prior observation criteria are satisfied.
#'
#' @inheritParams trimDemographics
#' @param reason `r reasonDoc("prior_observation")`
#' @inheritParams softValidationDoc
#'
#' @return A `cohort_table` with trimmed `cohort_start_date` containing only
#'   records satisfying the prior observation requirement, along with updated
#'   cohort settings and attrition. If `cohortId` is invalid or empty, a
#'   warning is issued and an empty `cohort_table` is returned.
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#'
#' cdm$cohort1 |>
#'   trimPriorObservation(minPriorObservation = 365)
#' }
trimPriorObservation <- function(cohort,
                                 minPriorObservation,
                                 cohortId = NULL,
                                 reason = "Prior observation requirement: {minPriorObservation} days",
                                 name = tableName(cohort),
                                 .softValidation = FALSE) {
  if (is.null(minPriorObservation)) {
    cli::cli_abort("`minPriorObservation` cannot be `NULL`.")
  }
  trimDemographicsInternal(
    cohort = cohort,
    cohortId = {{cohortId}},
    ageRange = NULL,
    ageUnit = "years",
    sex = NULL,
    minPriorObservation = minPriorObservation,
    minFutureObservation = NULL,
    missingName = missing(name),
    name = name,
    reason = reason,
    .softValidation = .softValidation
  )
}

#' Trim cohort on future observation
#'
#' @description
#' `trimFutureObservation()` filters records so that the specified minimum
#' future observation criteria are satisfied.
#'
#' @inheritParams trimDemographics
#' @param reason `r reasonDoc("future_observation")`
#' @inheritParams softValidationDoc
#'
#' @return A `cohort_table` containing only records satisfying the future
#'   observation requirement, along with updated cohort settings and attrition.
#'   If `cohortId` is invalid or empty, a warning is issued and an empty
#'   `cohort_table` is returned.
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#'
#' cdm$cohort1 |>
#'   trimFutureObservation(minFutureObservation = 30)
#' }
trimFutureObservation <- function(cohort,
                                  minFutureObservation,
                                  cohortId = NULL,
                                  reason = "Future observation requirement: {minFutureObservation} days",
                                  name = tableName(cohort),
                                  .softValidation = FALSE) {
  if (is.null(minFutureObservation)) {
    cli::cli_abort("`minFutureObservation` cannot be `NULL`.")
  }
  trimDemographicsInternal(
    cohort = cohort,
    cohortId = {{cohortId}},
    ageRange = NULL,
    ageUnit = "years",
    sex = NULL,
    minPriorObservation = NULL,
    minFutureObservation = minFutureObservation,
    missingName = missing(name),
    name = name,
    reason = reason,
    .softValidation = .softValidation
  )
}

trimDemographicsInternal <- function(cohort,
                                     cohortId,
                                     ageRange,
                                     sex,
                                     minPriorObservation,
                                     minFutureObservation,
                                     missingName,
                                     name,
                                     reason,
                                     ageUnit = "years",
                                     .softValidation = FALSE) {
  # checks
  name <- validateNameArgumentInternal(missingName, name, tableName(cohort))
  cohort <- omopgenerics::validateCohortArgument(cohort)
  cdm <- omopgenerics::validateCdmArgument(omopgenerics::cdmReference(cohort))
  cohortId <- omopgenerics::validateCohortIdArgument({{cohortId}}, cohort, validation = "warning")
  if (is.integer(ageRange)) {
    ageRange <- as.numeric(ageRange)
  } else if (is.list(ageRange)) {
    ageRange <- purrr::map(ageRange, \(x) if (is.integer(x)) as.numeric(x) else x)
  }
  ageRange <- validateDemographicRequirements(
    ageRange = ageRange,
    sex = sex,
    minPriorObservation = minPriorObservation,
    minFutureObservation = minFutureObservation,
    null = TRUE,
    length = NULL
  )
  omopgenerics::assertChoice(ageUnit, c("days", "years"), length = 1)
  omopgenerics::assertLogical(.softValidation, length = 1)

  if (length(cohortId) == 0) {
    cli::cli_warn("Returning empty cohort as `cohortId` is not valid.")
    cdm <- omopgenerics::emptyCohortTable(cdm = cdm, name = name)
    return(cdm[[name]])
  }

  # temp tables
  tablePrefix <- omopgenerics::tmpPrefix()
  tmpName <- omopgenerics::uniqueTableName(tablePrefix)
  tmpNewCohort <- omopgenerics::uniqueTableName(tablePrefix)

  cli::cli_inform(c("i" = "Building new trimmed cohort"))

  newCohort <- cohort |>
    dplyr::select(
      "cohort_definition_id",
      "subject_id",
      "cohort_start_date",
      "cohort_end_date"
    ) |>
    dplyr::compute(
      name = tmpNewCohort,
      temporary = FALSE,
      logPrefix = "CohortConstructor_trimDemographics_trimmed_"
    ) |>
    omopgenerics::newCohortTable(.softValidation = TRUE)

  if (!is.null(ageRange) ||
      !is.null(minPriorObservation) ||
      !is.null(minFutureObservation) ||
      !is.null(sex)) {
    cli::cli_inform(c("Adding demographics information"))
    newCohort <- newCohort |>
      PatientProfiles::addDemographics(
        age = FALSE,
        sex = !is.null(sex),
        priorObservation = !is.null(minPriorObservation),
        priorObservationType = "date",
        futureObservation = !is.null(minFutureObservation),
        futureObservationType = "date",
        dateOfBirth = TRUE,
        dateOfBirthName = "date_0",
        name = tmpNewCohort
      )
  }

  oldSet <- settings(cohort)
  if (!is.null(ageRange) &&
      is.null(sex) &&
      is.null(minPriorObservation) &&
      is.null(minFutureObservation)) {
    newSet <- reqAgeCohortSet(
      set = oldSet,
      targetIds = as.integer(cohortId),
      ageRange = ageRange,
      ageUnit = ageUnit
    )
  } else {
    newSet <- reqDemographicsCohortSet(
      set = oldSet,
      targetIds = as.integer(cohortId),
      ageRange = ageRange,
      sex = sex,
      minPriorObservation = minPriorObservation,
      minFutureObservation = minFutureObservation,
      requirementInteractions = TRUE
    )
    if (!is.null(ageRange)) {
      newSet <- newSet |>
        dplyr::mutate(
          "min_age" = as.character(.data$min_age),
          "max_age" = as.character(.data$max_age),
          "age_unit" = dplyr::if_else(.data$requirements, .env$ageUnit, NA_character_)
        )
    }
  }

  # insert settings
  cdm <- omopgenerics::insertTable(
    cdm = cdm,
    name = tmpName,
    table = newSet
  )
  newAtt <- newAttribute(newSet, omopgenerics::attrition(cohort), cohortId)
  newCod <- newAttribute(cdm[[tmpName]], attr(cohort, "cohort_codelist"), cohortId)

  cli::cli_inform(c("Creating initial cohort"))
  newCohort <- newCohort |>
    dplyr::rename("target_cohort_rand01" = "cohort_definition_id") |>
    dplyr::left_join(
      cdm[[tmpName]] |>
        dplyr::mutate(target_cohort_rand01 = as.integer(
          dplyr::if_else(
            is.na(.data$target_cohort_rand01),
            .data$cohort_definition_id,
            .data$target_cohort_rand01
          )
        )) |>
        dplyr::rename(dplyr::any_of(c("sex_req" = "sex"))),
      by = "target_cohort_rand01",
      relationship = "many-to-many"
    ) |>
    dplyr::relocate(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
    dplyr::compute(
      name = tmpNewCohort,
      temporary = FALSE,
      logPrefix = "CohortConstructor_trimDemographics_initial_"
    )

  newCohort <- newCohort |>
    omopgenerics::newCohortTable(
      cohortSetRef = newSet,
      cohortAttritionRef = newAtt,
      cohortCodelistRef = newCod,
      .softValidation = TRUE
    )

  newChangeIds <- newSet |>
    dplyr::filter(.data$requirements) |>
    dplyr::pull("cohort_definition_id")

  if (!is.null(sex)) {
    filterSexMissing <- ".data$sex != 'None'"
    if (isTRUE(needsIdFilter(cohort = cohort, cohortId = cohortId))) {
      filterSexMissing <- paste0(filterSexMissing, " | !.data$cohort_definition_id %in% newChangeIds")
    }

    cli::cli_inform(c("Trim sex"))
    newCohort <- newCohort |>
      dplyr::filter(!!rlang::parse_expr(filterSexMissing)) |>
      dplyr::compute(
        temporary = FALSE,
        name = tmpNewCohort,
        logPrefix = "CohortConstructor_trimDemographics_sexMissing_"
      ) |>
      omopgenerics::recordCohortAttrition(
        reason = validateReason(reason = "Non-missing sex", len = 1),
        cohortId = newChangeIds
      ) |>
      dplyr::filter(
        .data$sex == .data$sex_req | .data$sex_req == "Both"
      ) |>
      dplyr::compute(
        name = tmpNewCohort,
        temporary = FALSE,
        logPrefix = "CohortConstructor_trimDemographics_sex_"
      )
    # attrition
    uniqueSex <- unique(newSet$sex)
    for (ii in seq_along(uniqueSex)) {
      ids <- newSet |>
        dplyr::filter(.data$sex == .env$uniqueSex[ii]) |>
        dplyr::filter(.data$requirements)
      sexVal <- unique(ids$sex)
      ids <- ids$cohort_definition_id
      if (length(ids) > 0) {
        newCohort <- newCohort |>
          omopgenerics::recordCohortAttrition(
            reason = validateReason(reason = "Sex requirement: {sex}", len = 1, sex = sexVal),
            cohortId = ids
          )
      }
    }
  }

  if (!is.null(ageRange)) {
    cli::cli_inform(c("Trim age"))

    filterBirthMissing <- "!is.na(.data$date_0)"
    if (isTRUE(needsIdFilter(cohort = cohort, cohortId = cohortId))) {
      filterBirthMissing <- paste0(filterBirthMissing, " | !.data$cohort_definition_id %in% newChangeIds")
    }

    ageDateExprs <- datesAgeRange(ageRange, ageUnit = ageUnit, cohort = newCohort)

    newCohort <- newCohort |>
      dplyr::filter(!!rlang::parse_expr(filterBirthMissing)) |>
      dplyr::mutate(!!!ageDateExprs) |>
      dplyr::mutate(
        !!!caseAge(ageRange, ageUnit = ageUnit),
        "cohort_start_date" = dplyr::if_else(
          .data$cohort_start_date <= .data$new_cohort_start_date &
            .data$requirements == TRUE,
          .data$new_cohort_start_date,
          .data$cohort_start_date
        ),
        "cohort_end_date" = dplyr::case_when(
          .data$cohort_end_date <= .data$new_cohort_end_date &
            .data$requirements == TRUE ~ .data$cohort_end_date,
          .data$cohort_end_date >= .data$new_cohort_end_date &
            .data$requirements == TRUE ~ .data$new_cohort_end_date,
          .default = .data$cohort_end_date
        )
      ) |>
      dplyr::filter(.data$cohort_start_date <= .data$cohort_end_date) |>
      dplyr::compute(
        name = tmpNewCohort,
        temporary = FALSE,
        logPrefix = "CohortConstructor_trimDemographics_dates_"
      )
    # attrition
    uniqueRanges <- unique(newSet$age_range)
    for (ii in seq_along(uniqueRanges)) {
      ids <- newSet |>
        dplyr::filter(.data$age_range == .env$uniqueRanges[ii]) |>
        dplyr::filter(.data$requirements)
      minAge <- unique(ids$min_age)
      maxAge <- unique(ids$max_age)
      ids <- ids$cohort_definition_id
      if (length(ids) > 0) {
        newCohort <- newCohort |>
          omopgenerics::recordCohortAttrition(
            reason = validateReason(
              reason = reason,
              len = 1,
              minAge = minAge,
              maxAge = maxAge,
              ageUnit = ageUnit
            ),
            cohortId = ids
          )
      }
    }
  }

  if (!is.null(minPriorObservation)) {
    cli::cli_inform(c("Trim prior observation"))
    newCohort <- newCohort |>
      dplyr::mutate("min_prior_observation" = as.integer(.data$min_prior_observation)) |>
      dplyr::mutate(
        "new_cohort_start_date" = as.Date(clock::add_days(x = .data$prior_observation, n = .data$min_prior_observation)),
        "cohort_start_date" = dplyr::if_else(
          .data$new_cohort_start_date >= .data$cohort_start_date,
          .data$new_cohort_start_date,
          .data$cohort_start_date
        )
      ) |>
      dplyr::filter(.data$cohort_start_date <= .data$cohort_end_date) |>
      dplyr::compute(
        name = tmpNewCohort,
        temporary = FALSE,
        logPrefix = "CohortConstructor_trimDemographics_priorObs_"
      )
    # attrition
    uniquePrior <- unique(newSet$min_prior_observation)
    for (ii in seq_along(uniquePrior)) {
      ids <- newSet |>
        dplyr::filter(.data$min_prior_observation == .env$uniquePrior[ii]) |>
        dplyr::filter(.data$requirements)
      minPriorVal <- unique(ids$min_prior_observation)
      ids <- ids$cohort_definition_id
      if (length(ids) > 0) {
        newCohort <- newCohort |>
          omopgenerics::recordCohortAttrition(
            reason = validateReason(
              reason = reason,
              len = 1,
              minPriorObservation = minPriorVal
            ),
            cohortId = ids
          )
      }
    }
  }

  if (!is.null(minFutureObservation)) {
    cli::cli_inform(c("Trim future observation"))
    newCohort <- newCohort |>
      dplyr::filter(
        clock::date_count_between(start = .data$cohort_start_date, end = .data$future_observation, precision = "day") >=
          .data$min_future_observation
      ) |>
      dplyr::compute(
        name = tmpNewCohort,
        temporary = FALSE,
        logPrefix = "CohortConstructor_trimDemographics_futureObs_"
      )
    # attrition
    uniqueFuture <- unique(newSet$min_future_observation)
    for (ii in seq_along(uniqueFuture)) {
      ids <- newSet |>
        dplyr::filter(.data$min_future_observation == .env$uniqueFuture[ii]) |>
        dplyr::filter(.data$requirements)
      minFutureVal <- unique(ids$min_future_observation)
      ids <- ids$cohort_definition_id
      if (length(ids) > 0) {
        newCohort <- newCohort |>
          omopgenerics::recordCohortAttrition(
            reason = validateReason(
              reason = reason,
              len = 1,
              minFutureObservation = minFutureVal
            ),
            cohortId = ids
          )
      }
    }
  }

  # get original columns in settings
  trimCols <- c(
    if (!is.null(ageRange)) c("min_age", "max_age", "age_unit"),
    if (!is.null(sex)) "sex",
    if (!is.null(minPriorObservation)) "min_prior_observation",
    if (!is.null(minFutureObservation)) "min_future_observation"
  )

  newSet <- newSet |>
    dplyr::select(dplyr::all_of(
      c(
        "target_cohort_rand01",
        "cohort_definition_id",
        "cohort_name",
        trimCols
      )
    )) |>
    dplyr::mutate(
      target_cohort_rand01 = dplyr::if_else(
        is.na(.data$target_cohort_rand01),
        .data$cohort_definition_id,
        .data$target_cohort_rand01
      )
    ) |>
    dplyr::left_join(
      oldSet |>
        dplyr::select(!dplyr::any_of(c(
          trimCols, "cohort_name", "target_cohort_rand01"
        ))) |>
        dplyr::rename("target_cohort_rand01" = "cohort_definition_id"),
      by = "target_cohort_rand01"
    ) |>
    dplyr::select(!"target_cohort_rand01")

  # get original columns in cohort
  newCohort <- cohort |>
    dplyr::select(!c("cohort_start_date", "cohort_end_date")) |>
    dplyr::distinct() |>
    dplyr::rename("target_cohort_rand01" = "cohort_definition_id") |>
    dplyr::inner_join(
      newCohort |>
        dplyr::select(dplyr::all_of(
          c(
            "cohort_definition_id",
            "subject_id",
            "cohort_start_date",
            "cohort_end_date",
            "target_cohort_rand01"
          )
        )),
      by = unique(c("target_cohort_rand01", "subject_id"))
    ) |>
    dplyr::select(!"target_cohort_rand01") |>
    dplyr::relocate(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
    dplyr::compute(
      name = name,
      temporary = FALSE,
      overwrite = TRUE,
      logPrefix = "CohortConstructor_trimDemographics_original_"
    ) |>
    omopgenerics::newCohortTable(
      cohortSetRef = newSet,
      cohortAttritionRef = attrition(newCohort),
      cohortCodelistRef = newCod,
      .softValidation = .softValidation
    )

  omopgenerics::dropSourceTable(cdm = cdm, name = dplyr::starts_with(tablePrefix))

  addIndex(
    cohort = newCohort,
    cols = c("subject_id", "cohort_start_date")
  )

  cli::cli_inform(c("v" = "Cohort trimmed"))
  return(newCohort)
}

datesAgeRange <- function(ageRange, ageUnit = "years", cohort) {
  if (ageUnit == "years") {
    values <- lapply(ageRange, function(x) {
      if (!is.infinite(x[2])) {
        x[2] <- x[2] + 1
      }
      return(x)
    }) |>
      unlist() |>
      unique()
  } else {
    values <- unlist(ageRange) |>
      unique()
  }

  values <- values[!is.infinite(values)]
  values <- values[values != 0] |> as.integer()

  if (length(values) == 0) {
    return(list())
  }

  if (ageUnit == "days") {
    glue::glue("as.Date(clock::add_days(.data$date_0, {values}L))") |>
      rlang::parse_exprs() |>
      rlang::set_names(glue::glue("date_{values}"))
  } else if ("tbl_sql" %in% class(cohort)) {
    glue::glue(
      "dplyr::if_else(
  clock::get_month(.data$date_0) == 2 & clock::get_day(.data$date_0) == 29 & {!isLeap(values)},
  as.Date(paste0(as.character(as.integer(clock::get_year(.data$date_0) + {values})), '-03-01')),
  as.Date(clock::add_years(.data$date_0, {values})))"
    ) |>
      rlang::parse_exprs() |>
      rlang::set_names(glue::glue("date_{values}"))
  } else {
    glue::glue("as.Date(clock::add_years(.data$date_0, {values}, invalid = 'next'))") |>
      rlang::parse_exprs() |>
      rlang::set_names(glue::glue("date_{values}"))
  }
}

caseAge <- function(age, ageUnit = "years") {
  ageMin <- lapply(age, function(x) {
    x[1]
  }) |>
    prepareColStart("min_age")
  ageMax <- lapply(age, function(x) {
    x[2]
  }) |>
    prepareColEnd("max_age", ageUnit = ageUnit)
  c(ageMin, ageMax)
}

prepareColStart <- function(x, col) {
  num <- x |>
    unlist() |>
    unique() |>
    as.character()
  x <- paste0('.data$', col, ' == "', num, '" ~ .data$date_', num) |>
    paste0(collapse = ", ")
  x <- paste0("dplyr::case_when(", x, ", .default = .data$cohort_start_date)") |>
    rlang::parse_exprs() |>
    rlang::set_names(c("new_cohort_start_date"))
  return(x)
}

prepareColEnd <- function(x, col, ageUnit = "years") {
  num <- unique(unlist(x))
  infFlag <- any(is.infinite(num))
  num <- num[!is.infinite(num)]

  branches <- character()
  if (length(num) > 0) {
    if (ageUnit == "years") {
      branches <- paste0(
        '.data$', col, ' == "', as.character(num),
        '" ~ as.Date(clock::add_days(x = .data$date_', as.character(num + 1), ', n = -1L))'
      )
    } else {
      branches <- paste0(
        '.data$', col, ' == "', as.character(num),
        '" ~ .data$date_', as.character(num)
      )
    }
  }
  if (infFlag) {
    branches <- c(
      branches,
      paste0('.data$', col, ' == "Inf" ~ .data$cohort_end_date')
    )
  }

  x <- paste0("dplyr::case_when(", paste0(branches, collapse = ", "), ", .default = .data$cohort_end_date)") |>
    rlang::parse_exprs() |>
    rlang::set_names("new_cohort_end_date")
  return(x)
}

isLeap <- function(year) {
  (year %% 4 == 0 & year %% 100 != 0) | (year %% 400 == 0)
}

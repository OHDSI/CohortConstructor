#' Create cohorts based on patient age ranges
#'
#' @description
#' `ageCohort()` creates a cohort table based on patient age ranges. Each range
#' `c(min_age, max_age)` starts on the date the individual reaches
#' `min_age` (or `observation_period_start_date` when `inObservationAtMinAge = FALSE` and
#' they enter observation partway through the range) and ends the day before
#' reaching `max_age + 1` or at `observation_period_end_date`, whichever comes
#' first.
#'
#' @inheritParams cdmDoc
#' @inheritParams nameDoc
#' @param ageRange A length-2 numeric vector or a list of length-2 numeric
#'   vectors defining inclusive age ranges (e.g., `list(c(0, 17), c(18, 30))`).
#'   `Inf` is supported as the upper bound.
#' @param ageUnit Unit for `ageRange`: either `"years"` (default) or `"days"`.
#' @param inObservationAtMinAge Logical. If `FALSE`, individuals entering observation
#' partway through an age range join when they enter the data source and may
#' re-enter across multiple observation periods. If `TRUE`, individuals must be
#' in observation on the date they reach `min_age`.
#' @param cohortName Names of the created cohorts. Accepts a glue pattern using
#' `{min_age}`, `{max_age}`, and `{age_unit}`, or a character vector with one
#' name per age range.
#' @param reason `r reasonDoc("age")`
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
#' # Age ranges in years
#' cdm$cohort1 <- ageCohort(
#'   cdm = cdm,
#'   name = "cohort1",
#'   ageRange = list(c(0, 17), c(18, 30))
#' )
#'
#' # Age ranges in days
#' cdm$cohort2 <- ageCohort(
#'   cdm = cdm,
#'   name = "cohort2",
#'   ageRange = list(c(0, 30), c(31, 365)),
#'   ageUnit = "days"
#' )
#' }
ageCohort <- function(
    cdm,
    name,
    ageRange = list(c(0, 150)),
    ageUnit = "years",
    inObservationAtMinAge = FALSE,
    cohortName = "age_{min_age}_{max_age}_{age_unit}",
    reason = "Age requirement: {minAge} to {maxAge} {ageUnit}"
) {

  cdm <- omopgenerics::validateCdmArgument(cdm = cdm)
  name <- omopgenerics::validateNameArgument(name = name, cdm = cdm, validation = "warning")
  if (is.null(ageRange)) {
    cli::cli_abort("`ageRange` cannot be `NULL`.")
  }
  if (is.integer(ageRange)) {
    ageRange <- as.numeric(ageRange)
  } else if (is.list(ageRange)) {
    ageRange <- purrr::map(ageRange, \(x) if (is.integer(x)) as.numeric(x) else x)
  }
  ageRange <- validateDemographicRequirements(
    ageRange = ageRange,
    sex = NULL,
    minPriorObservation = NULL,
    minFutureObservation = NULL,
    null = TRUE,
    length = NULL
  )
  omopgenerics::assertChoice(ageUnit, c("days", "years"), length = 1)
  omopgenerics::assertLogical(inObservationAtMinAge, length = 1)
  omopgenerics::assertCharacter(cohortName)

  if (length(ageRange) == 0) {
    cli::cli_warn(c("!" = "No `ageRange` provided, returning empty cohort."))
    cdm <- omopgenerics::emptyCohortTable(cdm = cdm, name = name)
    return(cdm[[name]])
  }

  minAges <- purrr::map_dbl(ageRange, 1)
  maxAges <- purrr::map_dbl(ageRange, 2)
  if (any(is.na(minAges)) || any(is.na(maxAges))) {
    cli::cli_abort("`ageRange` values cannot contain `NA`.")
  }
  if (any(is.infinite(minAges))) {
    cli::cli_abort("Lower `ageRange` value cannot be infinite.")
  }
  if (any(minAges %% 1 != 0) || any(is.finite(maxAges) & maxAges %% 1 != 0)) {
    cli::cli_abort("Finite `ageRange` values must be whole numbers.")
  }
  cohortName <- evalCohortName(cohortName, minAges, maxAges, ageUnit)

  tablePrefix <- omopgenerics::tmpPrefix()
  tmpBase <- omopgenerics::uniqueTableName(tablePrefix)

  cli::cli_inform(c("i" = "Building age cohort"))

  studyPop <- cdm$person |>
    dplyr::filter(!is.na(.data$year_of_birth)) |>
    dplyr::mutate(
      "dob" = clock::date_build(
        year = as.integer(.data$year_of_birth),
        month = dplyr::coalesce(as.integer(.data$month_of_birth), 1L),
        day = dplyr::coalesce(as.integer(.data$day_of_birth), 1L)
      )
    ) |>
    dplyr::select("subject_id" = "person_id", "dob") |>
    dplyr::inner_join(
      cdm$observation_period |>
        dplyr::filter(
          !is.na(.data$observation_period_start_date),
          !is.na(.data$observation_period_end_date)
        ) |>
        dplyr::select(
          "subject_id" = "person_id",
          "observation_period_start_date",
          "observation_period_end_date"
        ),
      by = "subject_id"
    ) |>
    dplyr::compute(
      name = tmpBase,
      temporary = FALSE,
      logPrefix = "CohortConstructor_ageCohort_start_"
    )

  isSql <- "tbl_sql" %in% class(studyPop)
  set <- list()
  cohorts <- list()
  reasons <- character()

  for (k in seq_along(ageRange)) {
    minAge <- minAges[k]
    maxAge <- maxAges[k]
    nm <- cohortName[k]
    id <- as.integer(k)

    reasons <- c(
      reasons,
      validateReason(
        reason = reason,
        len = 1,
        minAge = minAge,
        maxAge = maxAge,
        ageUnit = ageUnit
      )
    )

    set[[k]] <- dplyr::tibble(
      cohort_definition_id = id,
      cohort_name = nm,
      min_age = as.character(minAge),
      max_age = as.character(maxAge),
      age_unit = ageUnit,
      age_at_entry = inObservationAtMinAge
    )

    ageDateExprs <- list(
      "min_age_date" = ageDateExpr(
        offset = as.integer(minAge),
        ageUnit = ageUnit,
        isSql = isSql,
        subtractOneDay = FALSE
      )
    )
    if (!is.infinite(maxAge)) {
      maxOffset <- if (ageUnit == "years") as.integer(maxAge) + 1L else as.integer(maxAge)
      ageDateExprs[["max_age_date"]] <- ageDateExpr(
        offset = maxOffset,
        ageUnit = ageUnit,
        isSql = isSql,
        subtractOneDay = (ageUnit == "years")
      )
    }

    startExpr <- if (isTRUE(inObservationAtMinAge)) {
      rlang::expr(.data$min_age_date)
    } else {
      rlang::expr(dplyr::if_else(
        .data$min_age_date < .data$observation_period_start_date,
        .data$observation_period_start_date,
        .data$min_age_date
      ))
    }

    endExpr <- if (is.infinite(maxAge)) {
      rlang::expr(.data$observation_period_end_date)
    } else {
      rlang::expr(dplyr::if_else(
        .data$max_age_date < .data$observation_period_end_date,
        .data$max_age_date,
        .data$observation_period_end_date
      ))
    }

    x <- studyPop |>
      dplyr::mutate(!!!ageDateExprs) |>
      dplyr::mutate(
        "cohort_definition_id" = !!id,
        "cohort_start_date" = !!startExpr,
        "cohort_end_date" = !!endExpr
      )

    if (isTRUE(inObservationAtMinAge)) {
      x <- x |>
        dplyr::filter(.data$observation_period_start_date <= .data$cohort_start_date)
    }

    cohorts[[k]] <- x |>
      dplyr::filter(.data$cohort_start_date <= .data$cohort_end_date) |>
      dplyr::select(
        "cohort_definition_id",
        "subject_id",
        "cohort_start_date",
        "cohort_end_date"
      )
  }

  combined <- purrr::reduce(cohorts, dplyr::union_all) |>
    dplyr::compute(
      name = name,
      temporary = FALSE,
      logPrefix = "CohortConstructor_ageCohort_"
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
    cohort_definition_id = seq_along(ageRange),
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

  omopgenerics::dropSourceTable(cdm = cdm, name = dplyr::starts_with(tablePrefix))

  addIndex(
    cohort = cdm[[name]],
    cols = c("subject_id", "cohort_start_date")
  )

  cli::cli_inform(c("v" = "Age cohort created"))
  return(cdm[[name]])
}

ageDateExpr <- function(offset, ageUnit, isSql, subtractOneDay = FALSE) {
  if (offset == 0L) {
    baseExpr <- rlang::expr(.data$dob)
  } else if (ageUnit == "days") {
    baseExpr <- rlang::expr(as.Date(clock::add_days(.data$dob, !!offset)))
  } else if (isSql) {
    leapOffset <- (offset %% 4L == 0L & offset %% 100L != 0L) | (offset %% 400L == 0L)
    if (leapOffset) {
      baseExpr <- rlang::expr(as.Date(clock::add_years(.data$dob, !!offset)))
    } else {
      baseExpr <- rlang::expr(
        dplyr::if_else(
          clock::get_month(.data$dob) == 2L & clock::get_day(.data$dob) == 29L,
          clock::date_build(
            year = as.integer(clock::get_year(.data$dob) + !!offset),
            month = 3L,
            day = 1L
          ),
          as.Date(clock::add_years(.data$dob, !!offset))
        )
      )
    }
  } else {
    baseExpr <- rlang::expr(as.Date(clock::add_years(.data$dob, !!offset, invalid = "next")))
  }

  if (isTRUE(subtractOneDay)) {
    rlang::expr(as.Date(clock::add_days(!!baseExpr, -1L)))
  } else {
    baseExpr
  }
}

evalCohortName <- function(cohortName, minAges, maxAges, ageUnit, call = parent.frame()) {
  maxAgeLabel <- ifelse(is.infinite(maxAges), "inf", as.character(maxAges))
  cohortName <- cohortName |>
    stringr::str_replace_all(pattern = "\\{minAge\\}", replacement = "\\{min_age\\}") |>
    stringr::str_replace_all(pattern = "\\{maxAge\\}", replacement = "\\{max_age\\}") |>
    stringr::str_replace_all(pattern = "\\{ageUnit\\}", replacement = "\\{age_unit\\}") |>
    purrr::map(\(x) {
      glue::glue(
        x,
        min_age = minAges,
        max_age = maxAgeLabel,
        age_unit = ageUnit
      )
    }) |>
    unlist() |>
    as.character()

  if (length(cohortName) != length(minAges)) {
    cli::cli_abort(
      c(x = "`cohortName` must have length 1 (with glue placeholders) or match the number of ranges in `ageRange`."),
      call = call
    )
  }
  if (anyDuplicated(cohortName) > 0) {
    cli::cli_abort(
      c(x = "Generated `cohortName` values must be unique (check for duplicate `ageRange` entries)."),
      call = call
    )
  }
  return(cohortName)
}

reqAgeCohortSet <- function(set,
                            targetIds,
                            ageRange,
                            ageUnit = "years") {
  if (!is.list(ageRange)) {
    ageRange <- list(ageRange)
  }

  ageRangeFormatted <- unlist(lapply(ageRange, function(x) {
    paste0(x[1], "_", x[2])
  }))

  combinations <- tidyr::expand_grid(
    requirements = TRUE,
    target_cohort_rand01 = as.integer(targetIds),
    age_range = ageRangeFormatted
  ) |>
    dplyr::mutate("cohort_definition_id" = .data$target_cohort_rand01) |>
    dplyr::group_by(.data$cohort_definition_id) |>
    dplyr::mutate("group_id" = dplyr::row_number()) |>
    dplyr::ungroup() |>
    dplyr::left_join(
      set |> dplyr::select("cohort_definition_id", "cohort_name"),
      by = "cohort_definition_id"
    ) |>
    dplyr::bind_rows(
      set |>
        dplyr::select("cohort_definition_id", "cohort_name") |>
        dplyr::filter(!.data$cohort_definition_id %in% targetIds) |>
        dplyr::mutate(
          "age_range" = "0_150",
          "group_id" = 1L,
          "requirements" = FALSE
        )
    ) |>
    dplyr::arrange(.data$group_id, .data$cohort_definition_id) |>
    dplyr::mutate(
      "cohort_definition_id" = as.integer(dplyr::if_else(
        .data$group_id == 1L,
        .data$cohort_definition_id,
        dplyr::row_number()
      ))
    )

  if (length(ageRange) > 1) {
    combinations <- combinations |>
      dplyr::mutate("cohort_name" = dplyr::if_else(
        .data$requirements,
        paste0(.data$cohort_name, "_", .data$group_id),
        .data$cohort_name
      ))
  }

  combinations |>
    dplyr::mutate(
      "min_age" = sub("_.*", "", .data$age_range),
      "max_age" = sub(".*_", "", .data$age_range),
      "age_unit" = dplyr::if_else(.data$requirements, .env$ageUnit, NA_character_)
    ) |>
    dplyr::select(!"group_id")
}

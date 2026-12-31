#' Generate a new cohort table restricting cohort entries to certain years
#'
#' @description
#' `yearCohorts()` splits a cohort into multiple cohorts, one for each year
#' within the specified range. For each year and selected cohort,
#' `cohort_start_date` and `cohort_end_date` are trimmed to fall between
#' 1 January and 31 December of that year, and records outside the year are
#' excluded. New cohorts are named by appending `_<year>` to the original
#' cohort name, with attrition updated and cohort codelists retained.
#'
#' @inheritParams cohortDoc
#' @inheritParams cohortIdSubsetDoc
#' @inheritParams nameDoc
#' @param years Length-2 numeric (integerish) vector `c(min_year, max_year)`
#'   specifying the inclusive lower and upper year bounds. Use `NA` for either
#'   bound to leave it unrestricted (inferred from the cohort's minimum
#'   `cohort_start_date` or maximum `cohort_end_date`). Defaults to
#'   `c(NA, NA)` (no restriction).
#' @inheritParams softValidationDoc
#'
#' @return A cohort table (`cohort_table` object) containing one cohort for
#'   each combination of selected `cohortId` and year in the resolved range,
#'   with `year`, `target_cohort_name`, and `target_cohort_definition_id` added
#'   to its settings. Returns an empty cohort table (with a warning) if
#'   `cohortId` is empty or if no records fall within the resolved year bounds.
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#'
#' cdm$cohort1 <- cdm$cohort1 |>
#'   yearCohorts(years = c(2000, 2002))
#'
#' settings(cdm$cohort1)
#' }
yearCohorts <- function(cohort,
                        years = c(NA, NA),
                        cohortId = NULL,
                        name = tableName(cohort),
                        .softValidation = FALSE) {
  splitCohortByPeriods(
    cohort = cohort,
    years = years,
    granularity = "year",
    cohortId = {{ cohortId }},
    name = name,
    missingName = missing(name),
    .softValidation = .softValidation,
    logPrefix = "CohortConstructor_yearCohorts_newCohort_"
  )
}

#' Generate a new cohort table restricting cohort entries to quarters of certain years
#'
#' @description
#' `quarterCohorts()` splits a cohort into multiple cohorts, one for each
#' calendar quarter (Q1–Q4) within the specified year range. For each quarter
#' and selected cohort, `cohort_start_date` and `cohort_end_date` are trimmed
#' to fall within the quarter boundaries, and records outside the quarter are
#' excluded. New cohorts are named by appending `_<year>_q<quarter>` to the
#' original cohort name, with attrition updated and cohort codelists retained.
#'
#' @inheritParams cohortDoc
#' @inheritParams cohortIdSubsetDoc
#' @inheritParams nameDoc
#' @param years Length-2 numeric (integerish) vector `c(min_year, max_year)`
#'   specifying the inclusive lower and upper year bounds. Use `NA` for either
#'   bound to leave it unrestricted (inferred from the cohort's minimum
#'   `cohort_start_date` or maximum `cohort_end_date`). Defaults to
#'   `c(NA, NA)` (no restriction).
#' @inheritParams softValidationDoc
#'
#' @return A cohort table (`cohort_table` object) containing one cohort for
#'   each quarter of each year in the resolved range and selected `cohortId`,
#'   with `year`, `quarter`, `target_cohort_name`, and
#'   `target_cohort_definition_id` added to its settings. Returns an empty
#'   cohort table (with a warning) if `cohortId` is empty or if no records fall
#'   within the resolved year bounds.
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#'
#' cdm$cohort1 <- cdm$cohort1 |>
#'   quarterCohorts(years = c(2000, 2001))
#'
#' settings(cdm$cohort1)
#' }
quarterCohorts <- function(cohort,
                           years = c(NA, NA),
                           cohortId = NULL,
                           name = tableName(cohort),
                           .softValidation = FALSE) {
  splitCohortByPeriods(
    cohort = cohort,
    years = years,
    granularity = "quarter",
    cohortId = {{ cohortId }},
    name = name,
    missingName = missing(name),
    .softValidation = .softValidation,
    logPrefix = "CohortConstructor_quarterCohorts_newCohort_"
  )
}

#' Generate a new cohort table restricting cohort entries to months of certain years
#'
#' @description
#' `monthCohorts()` splits a cohort into multiple cohorts, one for each
#' calendar month (1–12) within the specified year range. For each month and
#' selected cohort, `cohort_start_date` and `cohort_end_date` are trimmed to
#' fall within the calendar month (including leap years), and records outside
#' the month are excluded. New cohorts are named by appending
#' `_<year>_<month>` (zero-padded) to the original cohort name, with attrition
#' updated and cohort codelists retained.
#'
#' @inheritParams cohortDoc
#' @inheritParams cohortIdSubsetDoc
#' @inheritParams nameDoc
#' @param years Length-2 numeric (integerish) vector `c(min_year, max_year)`
#'   specifying the inclusive lower and upper year bounds. Use `NA` for either
#'   bound to leave it unrestricted (inferred from the cohort's minimum
#'   `cohort_start_date` or maximum `cohort_end_date`). Defaults to
#'   `c(NA, NA)` (no restriction).
#' @inheritParams softValidationDoc
#'
#' @return A cohort table (`cohort_table` object) containing one cohort for
#'   each month of each year in the resolved range and selected `cohortId`,
#'   with `year`, `month`, `target_cohort_name`, and
#'   `target_cohort_definition_id` added to its settings. Returns an empty
#'   cohort table (with a warning) if `cohortId` is empty or if no records fall
#'   within the resolved year bounds.
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#'
#' cdm$cohort1 <- cdm$cohort1 |>
#'   monthCohorts(years = c(2000, 2000))
#'
#' settings(cdm$cohort1)
#' }
monthCohorts <- function(cohort,
                         years = c(NA, NA),
                         cohortId = NULL,
                         name = tableName(cohort),
                         .softValidation = FALSE) {
  splitCohortByPeriods(
    cohort = cohort,
    years = years,
    granularity = "month",
    cohortId = {{ cohortId }},
    name = name,
    missingName = missing(name),
    .softValidation = .softValidation,
    logPrefix = "CohortConstructor_monthCohorts_newCohort_"
  )
}

# Internal shared engine for splitting cohorts across date periods
splitCohortByPeriods <- function(cohort,
                                 years,
                                 granularity,
                                 cohortId,
                                 name,
                                 missingName,
                                 .softValidation,
                                 logPrefix) {
  # checks
  name <- validateNameArgumentInternal(missingName, name, tableName(cohort))
  cohort <- omopgenerics::validateCohortArgument(cohort)
  cdm <- omopgenerics::validateCdmArgument(omopgenerics::cdmReference(cohort))
  cohortId <- omopgenerics::validateCohortIdArgument({{ cohortId }}, cohort, validation = "warning")
  omopgenerics::assertLogical(.softValidation)

  # allow default logical c(NA, NA) before numeric assertion
  if (is.logical(years) && all(is.na(years))) {
    years <- as.integer(years)
  }
  omopgenerics::assertNumeric(years, integerish = TRUE, length = 2, na = TRUE)
  if (length(years) != 2L) {
    cli::cli_abort("`years` must be a length-2 vector (e.g., `c(min_year, max_year)` or `c(NA, NA)`).")
  }
  years <- as.integer(years)
  if (!is.na(years[1]) && !is.na(years[2]) && years[1] > years[2]) {
    cli::cli_abort("`years[1]` ({years[1]}) must be less than or equal to `years[2]` ({years[2]}).")
  }

  if (length(cohortId) == 0) {
    cli::cli_warn("Returning empty cohort as `cohortId` is not valid.")
    cdm <- omopgenerics::emptyCohortTable(cdm = cdm, name = name)
    return(cdm[[name]])
  }

  # resolve unrestricted (NA) year bounds from the selected cohort entries
  if (any(is.na(years))) {
    dateRange <- cohort
    if (isTRUE(needsIdFilter(cohort = cohort, cohortId = cohortId))) {
      dateRange <- dateRange |>
        dplyr::filter(.data$cohort_definition_id %in% .env$cohortId)
    }
    dateRange <- dateRange |>
      dplyr::summarise(
        "min_date" = min(.data$cohort_start_date, na.rm = TRUE),
        "max_date" = max(.data$cohort_end_date, na.rm = TRUE)
      ) |>
      dplyr::collect()

    inferredMin <- if (nrow(dateRange) == 0 || is.na(dateRange$min_date)) {
      NA_integer_
    } else {
      as.integer(format(as.Date(dateRange$min_date), "%Y"))
    }
    inferredMax <- if (nrow(dateRange) == 0 || is.na(dateRange$max_date)) {
      NA_integer_
    } else {
      as.integer(format(as.Date(dateRange$max_date), "%Y"))
    }

    if (is.na(years[1])) years[1] <- inferredMin
    if (is.na(years[2])) years[2] <- inferredMax
  }

  if (is.na(years[1]) || is.na(years[2])) {
    cli::cli_warn("No cohort entries found to infer `years` bounds; returning empty cohort.")
    cdm <- omopgenerics::emptyCohortTable(cdm = cdm, name = name)
    return(cdm[[name]])
  }

  if (years[1] > years[2]) {
    cli::cli_warn("No cohort entries fall within the specified `years` range; returning empty cohort.")
    cdm <- omopgenerics::emptyCohortTable(cdm = cdm, name = name)
    return(cdm[[name]])
  }

  periods <- buildPeriods(yearSeq = seq.int(years[1], years[2]), granularity = granularity)

  # capture metadata before compute() strips cohort attributes
  originalAttrition <- attrition(cohort)
  codelist <- attr(cohort, "cohort_codelist")

  # temp table setup
  tablePrefix <- omopgenerics::tmpPrefix()
  tmpName <- omopgenerics::uniqueTableName(tablePrefix)

  # build settings and period-bounds mapping table (period-outer row order)
  periodCols <- setdiff(colnames(periods), c("period_start", "period_end", "suffix"))
  dropCols <- c(colnames(periods), "target_cohort_name", "target_cohort_definition_id")

  baseSets <- cohort |>
    settings() |>
    dplyr::filter(.data$cohort_definition_id %in% .env$cohortId) |>
    dplyr::select(-dplyr::any_of(dropCols)) |>
    dplyr::rename("target_cohort_name" = "cohort_name")

  sets <- periods |>
    dplyr::cross_join(baseSets) |>
    dplyr::mutate(
      "cohort_name" = paste0(.data$target_cohort_name, "_", .data$suffix),
      "new_cohort_definition_id" = dplyr::row_number()
    )

  tmpTable <- sets |>
    dplyr::transmute(
      "cohort_definition_id" = .data$cohort_definition_id,
      "new_cohort_definition_id" = .data$new_cohort_definition_id,
      "period_start" = .data$period_start,
      "period_end" = .data$period_end
    )

  cdm <- omopgenerics::insertTable(
    cdm = cdm,
    name = tmpName,
    table = tmpTable,
    temporary = TRUE
  )

  # join period bounds, filter overlapping records, clamp dates, and compute once
  cohort <- cohort |>
    dplyr::inner_join(
      cdm[[tmpName]],
      by = "cohort_definition_id",
      relationship = "many-to-many"
    ) |>
    dplyr::filter(
      .data$cohort_start_date <= .data$period_end,
      .data$cohort_end_date >= .data$period_start
    ) |>
    dplyr::mutate(
      "cohort_start_date" = dplyr::if_else(
        .data$cohort_start_date < .data$period_start,
        .data$period_start,
        .data$cohort_start_date
      ),
      "cohort_end_date" = dplyr::if_else(
        .data$cohort_end_date > .data$period_end,
        .data$period_end,
        .data$cohort_end_date
      )
    ) |>
    dplyr::select(-"cohort_definition_id", -"period_start", -"period_end") |>
    dplyr::rename("cohort_definition_id" = "new_cohort_definition_id") |>
    dplyr::relocate(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
    dplyr::compute(
      name = name,
      temporary = FALSE,
      logPrefix = logPrefix
    )

  # build new settings with expected column order
  newSet <- sets |>
    dplyr::select(-"suffix", -"period_start", -"period_end") |>
    dplyr::rename(
      "target_cohort_definition_id" = "cohort_definition_id",
      "cohort_definition_id" = "new_cohort_definition_id"
    ) |>
    dplyr::relocate(
      "cohort_definition_id",
      "cohort_name",
      "target_cohort_definition_id",
      dplyr::all_of(periodCols),
      "target_cohort_name"
    )

  # build new attrition (vectorized)
  counts <- cohort |>
    dplyr::summarise(
      "number_records" = dplyr::n(),
      "number_subjects" = dplyr::n_distinct(.data$subject_id),
      .by = "cohort_definition_id"
    ) |>
    dplyr::collect() |>
    dplyr::mutate(dplyr::across(dplyr::everything(), as.integer))

  baseAttrition <- sets |>
    dplyr::select(
      "cohort_definition_id" = "new_cohort_definition_id",
      "target_cohort_definition_id" = "cohort_definition_id",
      "period_start",
      "period_end"
    ) |>
    dplyr::inner_join(
      originalAttrition |>
        dplyr::rename("target_cohort_definition_id" = "cohort_definition_id"),
      by = "target_cohort_definition_id",
      relationship = "many-to-many"
    )

  stepAttrition <- baseAttrition |>
    dplyr::filter(.data$reason_id == max(.data$reason_id), .by = "cohort_definition_id") |>
    dplyr::select(-"excluded_subjects", -"excluded_records") |>
    dplyr::rename(
      "excluded_subjects" = "number_subjects",
      "excluded_records" = "number_records"
    ) |>
    dplyr::left_join(counts, by = "cohort_definition_id") |>
    dplyr::mutate(
      "number_records" = dplyr::coalesce(.data$number_records, 0L),
      "number_subjects" = dplyr::coalesce(.data$number_subjects, 0L),
      "excluded_subjects" = as.integer(.data$excluded_subjects - .data$number_subjects),
      "excluded_records" = as.integer(.data$excluded_records - .data$number_records),
      "reason_id" = as.integer(.data$reason_id + 1L),
      "reason" = paste0(
        "Restrict to observations between: ", .data$period_start, " and ", .data$period_end
      )
    )

  newAttrition <- dplyr::bind_rows(baseAttrition, stepAttrition) |>
    dplyr::select(-"target_cohort_definition_id", -"period_start", -"period_end") |>
    dplyr::arrange(.data$cohort_definition_id, .data$reason_id)

  # build new codelist safely before dropping tmpName
  newCodelist <- NULL
  if (!is.null(codelist)) {
    newCodelist <- cdm[[tmpName]] |>
      dplyr::select(
        "target_cohort_definition_id" = "cohort_definition_id",
        "cohort_definition_id" = "new_cohort_definition_id"
      ) |>
      dplyr::inner_join(
        codelist |>
          dplyr::rename("target_cohort_definition_id" = "cohort_definition_id"),
        by = "target_cohort_definition_id",
        relationship = "many-to-many"
      ) |>
      dplyr::select(!"target_cohort_definition_id") |>
      dplyr::collect()
  }

  # assemble cohort_table and clean up
  cohort <- cohort |>
    omopgenerics::newCohortTable(
      cohortSetRef = newSet,
      cohortAttritionRef = newAttrition,
      cohortCodelistRef = newCodelist,
      .softValidation = .softValidation
    )

  omopgenerics::dropSourceTable(cdm = cdm, name = dplyr::starts_with(tablePrefix))

  useIndexes <- getOption("CohortConstructor.use_indexes")
  if (!isFALSE(useIndexes)) {
    addIndex(
      cohort = cohort,
      cols = c("subject_id", "cohort_start_date")
    )
  }

  return(cohort)
}

# Internal helper to construct period start/end lookup tables
buildPeriods <- function(yearSeq, granularity) {
  if (granularity == "year") {
    tibble::tibble(
      "year" = yearSeq,
      "period_start" = as.Date(sprintf("%04d-01-01", yearSeq)),
      "period_end" = as.Date(sprintf("%04d-12-31", yearSeq)),
      "suffix" = as.character(yearSeq)
    )
  } else if (granularity == "quarter") {
    tidyr::expand_grid(
      "year" = yearSeq,
      "quarter" = 1:4
    ) |>
      dplyr::mutate(
        "start_month" = (.data$quarter - 1L) * 3L + 1L,
        "next_year" = dplyr::if_else(.data$quarter == 4L, .data$year + 1L, .data$year),
        "next_month" = dplyr::if_else(.data$quarter == 4L, 1L, .data$start_month + 3L),
        "period_start" = as.Date(sprintf("%04d-%02d-01", .data$year, .data$start_month)),
        "period_end" = as.Date(sprintf("%04d-%02d-01", .data$next_year, .data$next_month)) - 1L,
        "suffix" = sprintf("%04d_q%d", .data$year, .data$quarter)
      ) |>
      dplyr::select("year", "quarter", "period_start", "period_end", "suffix")
  } else {
    tidyr::expand_grid(
      "year" = yearSeq,
      "month" = 1:12
    ) |>
      dplyr::mutate(
        "next_year" = dplyr::if_else(.data$month == 12L, .data$year + 1L, .data$year),
        "next_month" = dplyr::if_else(.data$month == 12L, 1L, .data$month + 1L),
        "period_start" = as.Date(sprintf("%04d-%02d-01", .data$year, .data$month)),
        "period_end" = as.Date(sprintf("%04d-%02d-01", .data$next_year, .data$next_month)) - 1L,
        "suffix" = sprintf("%04d_%02d", .data$year, .data$month)
      ) |>
      dplyr::select("year", "month", "period_start", "period_end", "suffix")
  }
}

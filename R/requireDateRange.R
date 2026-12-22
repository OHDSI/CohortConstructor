#' Require that an index date is within a date range
#'
#' @description
#' `requireInDateRange()` filters cohort records, keeping only those for
#' which the index date is within the specified date range.
#'
#' @inheritParams cohortDoc
#' @inheritParams cohortIdModifyDoc
#' @inheritParams nameDoc
#' @param dateRange A date vector of length two with the minimum and maximum
#' dates between which the index date must have been observed. Use `NA` to
#' leave either bound open.
#' @param indexDate Name of the column in the cohort that contains the date of
#' interest.
#' @inheritParams atFirstDoc
#' @param reason `r reasonDoc("in_date_range")`
#'
#' @return The cohort table with any cohort entries outside of the date range
#' dropped
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#'
#' cdm$cohort2 <- cdm$cohort1 |>
#'   requireInDateRange(
#'     indexDate = "cohort_start_date",
#'     dateRange = as.Date(c("2010-01-01", "2019-01-01")),
#'     name = "cohort2"
#'   )
#'
#' # modify same input cohort table to start between 2010 until end of data
#' cdm$cohort1 <- cdm$cohort1 |>
#'   requireInDateRange(
#'     indexDate = "cohort_start_date",
#'     dateRange = as.Date(c("2010-01-01", NA))
#'   )
#' }
requireInDateRange <- function(cohort,
                               dateRange,
                               cohortId = NULL,
                               indexDate = "cohort_start_date",
                               atFirst = FALSE,
                               reason = "{indexDate} {temporality} {date}{atFirst}",
                               name = tableName(cohort)) {
  # checks
  name <- validateNameArgumentInternal(missing(name), name, tableName(cohort))
  cohort <- omopgenerics::validateCohortArgument(cohort)
  validateCohortColumn(indexDate, cohort, class = "date")
  cdm <- omopgenerics::validateCdmArgument(omopgenerics::cdmReference(cohort))
  cohortId <- omopgenerics::validateCohortIdArgument({{cohortId}}, cohort, validation = "warning")
  dateRange <- validateDateRange(dateRange)
  omopgenerics::assertLogical(atFirst, length = 1)

  if (all(isUnbound(dateRange))) {
    cohort <- notModified(cohort, name)
    return(cohort)
  }

  # prepare reason
  atFirstReason <- ifelse(atFirst, ". Requirement applied to the first entry", "")
  bounded <- !isUnbound(dateRange)
  reason <- validateReason(
    reason = reason,
    len = sum(bounded),
    indexDate = indexDate,
    date = dateRange[bounded],
    temporality = c("after", "before")[bounded],
    atFirst = atFirstReason
  )

  # Match each supplied bound to its reason.
  bounds <- which(bounded)
  for (i in seq_along(bounds)) {
    bound <- bounds[i]
    range <- as.Date(c(NA, NA))
    range[bound] <- dateRange[bound]
    cohort <- requireInternal(
      cohort = cohort,
      cohortId = cohortId,
      atFirst = atFirst,
      params = list(
        add_type = "none",
        colname = indexDate,
        remove_column = FALSE,
        filter_type = "range",
        range_min = range[1],
        range_max = range[2]
      ),
      reason = reason[i],
      name = name
    )
  }

  return(cohort)
}

#' Trim cohort dates to be within a date range
#'
#' @description
#' `trimToDateRange()` resets the cohort start and end date based on the
#' specified date range. Records that fall entirely outside the range are
#' dropped, and cohort attrition is recorded separately for each supplied
#' bound. Cohorts not listed in `cohortId` remain unchanged.
#'
#' @inheritParams cohortDoc
#' @inheritParams cohortIdModifyDoc
#' @inheritParams nameDoc
#' @param dateRange A `Date` vector of length 2 giving the lower and upper
#'   bounds to which `startDate` and `endDate` are trimmed. Use
#'   `NA` for either bound to leave that side unbounded.
#' @param reason Character vector with one reason per supplied date bound, in
#' lower-then-upper order, or a glue expression producing one reason per bound.
#' Glue expressions can contain `{startDate}`, `{endDate}`, and `{dateRange}`.
#' @param startDate Character string naming the date column in `cohort` with
#'   the earliest date.
#' @param endDate Character string naming the date column in `cohort` with the
#'   latest date.
#' @inheritParams softValidationDoc
#'
#' @return A `cohort_table` object with record timings updated to only be
#'   within the date range. Any records with all time outside of the
#'   range are dropped, and cohort attrition is recorded for each
#'   supplied bound. If no valid `cohortId` is supplied, the entry
#'   cohort is returned with a warning.
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#'
#' cdm$cohort2 <- cdm$cohort1 |>
#'   trimToDateRange(
#'     startDate = "cohort_start_date",
#'     endDate = "cohort_end_date",
#'     dateRange = as.Date(c("2015-01-01", "2015-12-31")),
#'     name = "cohort2"
#'   )
#'
#' cdm$cohort1 <- cdm$cohort1 |>
#'   trimToDateRange(
#'     dateRange = as.Date(c(NA, "2015-12-31"))
#'   )
#' }
trimToDateRange <- function(cohort,
                            dateRange,
                            cohortId = NULL,
                            startDate = "cohort_start_date",
                            endDate = "cohort_end_date",
                            .softValidation = FALSE,
                            reason = c("{startDate} trimmed >= {dateRange[1]}", "{endDate} trimmed <= {dateRange[2]}"),
                            name = tableName(cohort)) {
  # checks
  name <- validateNameArgumentInternal(missing(name), name, tableName(cohort))
  cohort <- omopgenerics::validateCohortArgument(cohort)
  validateCohortColumn(startDate, cohort, class = "date")
  validateCohortColumn(endDate, cohort, class = "date")
  cdm <- omopgenerics::validateCdmArgument(omopgenerics::cdmReference(cohort))
  cohortId <- omopgenerics::validateCohortIdArgument({{cohortId}}, cohort, validation = "warning")
  dateRange <- validateDateRange(dateRange)
  omopgenerics::assertLogical(.softValidation)
  bounded <- !isUnbound(dateRange)
  if (missing(reason)) {
    reason <- reason[bounded]
  }
  reason <- validateReason(
    reason = reason,
    len = sum(bounded),
    startDate = startDate,
    endDate = endDate,
    dateRange = dateRange
  )

  if (length(cohortId) == 0) {
    cli::cli_warn("Returning entry cohort as `cohortId` is not valid.")
    # return entry cohort as cohortId is used to modify not subset
    cdm[[name]] <- cohort |>
      dplyr::compute(
        name = name, temporary = FALSE,
        logPrefix = "CohortConstructor_trimToDateRange_entry_"
      )
    return(cdm[[name]])
  }

  # temp tables
  tablePrefix <- omopgenerics::tmpPrefix()
  tmpNewCohort <- omopgenerics::uniqueTableName(tablePrefix)
  tmpUnchanged <- omopgenerics::uniqueTableName(tablePrefix)
  cdm <- filterCohortInternal(cdm, cohort, cohortId, tmpNewCohort, tmpUnchanged)
  newCohort <- cdm[[tmpNewCohort]]

  # trim start
  reasonIndex <- 0L
  if (!is.na(dateRange[1])) {
    reasonIndex <- reasonIndex + 1L
    newCohort <- newCohort |>
      trimStartDate(
        startDate = startDate,
        endDate = endDate,
        minDate = dateRange[1]
      ) |>
      dplyr::compute(
        name = tmpNewCohort, temporary = FALSE,
        logPrefix = "CohortConstructor_trimToDateRange_start_"
      ) |>
      omopgenerics::recordCohortAttrition(
        reason = reason[reasonIndex], cohortId = cohortId
      )
  }

  # trim end
  if (!is.na(dateRange[2])) {
    reasonIndex <- reasonIndex + 1L
    newCohort <- newCohort |>
      trimEndDate(
        startDate = startDate,
        endDate = endDate,
        maxDate = dateRange[2]
      ) |>
      dplyr::compute(
        name = tmpNewCohort, temporary = FALSE,
        logPrefix = "CohortConstructor_trimToDateRange_end_"
      ) |>
      omopgenerics::recordCohortAttrition(
        reason = reason[reasonIndex], cohortId = cohortId
      )
  }

  if (isTRUE(needsIdFilter(cohort, cohortId))) {
    newCohort <- newCohort |>
      # join non modified cohorts
      dplyr::union_all(cdm[[tmpUnchanged]]) |>
      dplyr::compute(
        name = tmpNewCohort, temporary = FALSE,
        logPrefix = "CohortConstructor_requireDateRange_union_"
      )
  }

  newCohort <- newCohort |>
    dplyr::compute(
      name = name, temporary = FALSE,
      logPrefix = "CohortConstructor_trimToDateRange_newCohort_"
    ) |>
    omopgenerics::newCohortTable(.softValidation = .softValidation)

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

trimStartDate <- function(cohort,
                          startDate,
                          endDate,
                          minDate) {
  cohort <- cohort |>
    dplyr::mutate(
      !!startDate := dplyr::if_else(
        .data[[startDate]] <= !!minDate,
        as.Date(minDate),
        .data[[startDate]]
      )
    ) |>
    dplyr::filter(.data[[startDate]] <= .data[[endDate]])
  return(cohort)
}

trimEndDate <- function(cohort,
                        startDate,
                        endDate,
                        maxDate) {
  cohort <- cohort |>
    dplyr::mutate(!!endDate := dplyr::if_else(
      .data[[endDate]] >= !!maxDate,
      as.Date(maxDate),
      .data[[endDate]]
    )) |>
    dplyr::filter(.data[[startDate]] <= .data[[endDate]])
  return(cohort)
}

requireDateRangeInternal <- function(newCohort, tmpNewCohort, indexDate, cohortId, dateRange, filt1, filt2, reason1, reason2) {
  # requirement
  if (!is.na(dateRange[1])) {
    newCohort <- newCohort |>
      dplyr::filter(!!!filt1) |>
      dplyr::compute(
        name = tmpNewCohort, temporary = FALSE,
        logPrefix = "CohortConstructor_requireDateRangeInternal_dateRange1_"
      ) |>
      omopgenerics::recordCohortAttrition(reason = reason1,
                                          cohortId = cohortId)
  }
  if (!is.na(dateRange[2])) {
    newCohort <- newCohort |>
      dplyr::filter(!!!filt2) |>
      dplyr::compute(
        name = tmpNewCohort, temporary = FALSE,
        logPrefix = "CohortConstructor_requireDateRangeInternal_dateRange2_"
      ) |>
      omopgenerics::recordCohortAttrition(reason = reason2,
                                          cohortId = cohortId)
  }
  return(newCohort)
}

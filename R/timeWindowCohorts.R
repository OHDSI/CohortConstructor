#' Split cohorts based on time-windows
#'
#' @description
#' `timeWindowCohorts()` creates new cohorts by restricting existing cohort
#' records to one or more day-based time windows relative to each record's
#' `cohort_start_date`. For each selected cohort in `cohortId` and each entry
#' in `window`, `cohort_start_date` is shifted forward by the lower bound and
#' `cohort_end_date` is set to the earlier of the shifted upper bound (or the
#' original end date when the upper bound is infinite) and the original
#' `cohort_end_date`. Records whose new start date falls after the original
#' `cohort_end_date` are dropped and recorded in cohort attrition. New cohorts
#' are named `<target_cohort_name>_<window_name>` and are bound with the
#' original cohorts when `keepOriginalCohorts` is `TRUE`.
#' @inheritParams cohortDoc
#' @inheritParams cohortIdSubsetDoc
#' @inheritParams nameDoc
#' @inheritParams keepOriginalCohortsDoc
#' @param window A list specifying the time windows (in days) used to split the
#' cohort. Each element must be a numeric vector of length 2:
#' `c(start_day, end_day)`, where the values are days since `cohort_start_date`.
#' Use `Inf` as the end value to indicate a window that extends until the
#' subject's `cohort_end_date`. If the list is named, window names will be used
#' to identify the output cohorts
#' @inheritParams softValidationDoc
#'
#' @export
#'
#' @return A `cohort_table` object stored in `cdm` under `name`, containing
#'   the time-window cohorts (along with the original cohorts when
#'   `keepOriginalCohorts` is `TRUE`). Its settings retain the original
#'   setting columns plus `window` and `target_cohort_name`, and its
#'   attrition records the rows retained within each window. If
#'   `cohortId` is empty, an empty cohort table is returned with a
#'   warning; if `window` is empty or the input cohort has no records,
#'   the subset specified by `cohortId` is returned.
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#' # if "cohort1" contained pregnancy episodes, we can generate trimester-specific
#' # cohorts with this function
#' cdm$pregnancy_trimesters <- timeWindowCohorts(
#'   cohort = cdm$cohort1,
#'   window = list(
#'     "trimester_1" = c(0, 90),
#'     "trimester_2" = c(91,180),
#'     "trimester_3" = c(181, Inf)
#'   ),
#'   cohortId = NULL,
#'   keepOriginalCohorts = FALSE,
#'   name = "pregnancy_trimesters"
#' )
#' }
timeWindowCohorts <- function(cohort,
                              window,
                              cohortId = NULL,
                              keepOriginalCohorts = FALSE,
                              name = tableName(cohort),
                              .softValidation = FALSE) {
  # checks
  name <- validateNameArgumentInternal(missing(name), name, tableName(cohort))
  cohort <- omopgenerics::validateCohortArgument(cohort)
  cdm <- omopgenerics::validateCdmArgument(omopgenerics::cdmReference(cohort))
  cohortId <- omopgenerics::validateCohortIdArgument({{cohortId}}, cohort, validation = "warning")
  window <- omopgenerics::validateWindowArgument(window)
  omopgenerics::assertLogical(keepOriginalCohorts, length = 1)
  omopgenerics::assertLogical(.softValidation, length = 1)

  if (length(cohortId) == 0) {
    cli::cli_warn("Returning empty cohort as `cohortId` is not valid.")
    cdm <- omopgenerics::emptyCohortTable(cdm = cdm, name = name)
    return(cdm[[name]])
  }

  if (length(window) == 0 ||
      sum(cohortCount(cohort)$number_records) == 0) {
    return(
      subsetCohorts(
        cohort = cohort,
        cohortId = cohortId,
        name = name,
        .softValidation = .softValidation
      )
    )
  }

  # prefix
  prefix <- omopgenerics::tmpPrefix()

  # New cohort settings
  newSetName <- omopgenerics::uniqueTableName(prefix = prefix)
  newSet <- settings(cohort) |>
    dplyr::select(!dplyr::any_of(c(
      "window_1", "window_2", "window",
      "target_cohort_id", "target_cohort_name", "target_cohort_table_name"
    ))) |>
    dplyr::filter(.data$cohort_definition_id %in% .env$cohortId) |>
    dplyr::mutate("target_cohort_table_name" = tableName(cohort)) |>
    dplyr::rename(
      "target_cohort_id" = "cohort_definition_id",
      "target_cohort_name" = "cohort_name"
    ) |>
    dplyr::cross_join(
      dplyr::tibble(
        cohort_name = names(window),
        window_1 = purrr::map_dbl(window, ~ .x[1]),
        window_2 = purrr::map_dbl(window, ~ {if (is.infinite(.x[2])) NA_real_ else .x[2]})
      )
    ) |>
    dplyr::mutate(
      cohort_definition_id = dplyr::row_number(),
      cohort_name = paste0(.data$target_cohort_name, "_", .data$cohort_name),
      window = dplyr::if_else(
        is.na(.data$window_2),
        paste0("[", .data$window_1, ", Inf]"),
        paste0("[", .data$window_1, ", ", .data$window_2, "]")
      )
    )
  cdm <- omopgenerics::insertTable(
    cdm = cdm, name = newSetName, table = newSet
  )
  addIndex(
    cohort = cdm[[newSetName]],
    cols = c("cohort_name")
  )

  # New cohort attrition
  newAttrition <- attrition(cohort) |>
    dplyr::rename("target_cohort_id" = "cohort_definition_id") |>
    dplyr::inner_join(
      newSet |>
        dplyr::select(dplyr::all_of(c("cohort_definition_id", "target_cohort_id"))),
      by = "target_cohort_id"
    ) |>
    dplyr::select(!"target_cohort_id")
  # New cohort codelist
  newCodelist <- attr(cohort, "cohort_codelist") |>
    dplyr::rename("target_cohort_id" = "cohort_definition_id") |>
    dplyr::collect() |>
    dplyr::inner_join(
      newSet |>
        dplyr::select(dplyr::all_of(c("cohort_definition_id", "target_cohort_id"))),
      by = "target_cohort_id"
    ) |>
    dplyr::select(!"target_cohort_id")

  # cohort
  newCohortName <- omopgenerics::uniqueTableName(prefix = prefix)
  colsDrop <- colnames(newSet)
  colsDrop <- colsDrop[colsDrop != "target_cohort_id"]
  newCohort <- cohort |>
    dplyr::rename("target_cohort_id" = "cohort_definition_id") |>
    dplyr::select(!dplyr::any_of(colsDrop)) |>
    dplyr::compute(name = newCohortName, temporary = FALSE)

  addIndex(
    cohort = newCohort,
    cols = c("cohort_name")
  )

  newCohort <- newCohort |>
    dplyr::inner_join(cdm[[newSetName]], by = "target_cohort_id") |>
    dplyr::compute(name = newCohortName, temporary = FALSE) |>
    omopgenerics::newCohortTable(
      cohortSetRef = newSet |>
        dplyr::select(dplyr::all_of(c(
          "cohort_definition_id", "cohort_name", "window", "target_cohort_name",
          colnames(settings(cohort))
        ))),
      cohortAttritionRef = newAttrition,
      cohortCodelistRef = newCodelist,
      .softValidation = TRUE
    ) |>
    dplyr::mutate(
      date_1 = as.Date(clock::add_days(.data$cohort_start_date, .data$window_1)),
      date_2 = dplyr::if_else(
        is.na(.data$window_2),
        .data$cohort_end_date,
        as.Date(clock::add_days(.data$cohort_start_date, .data$window_2))
      )
    ) |>
    # drop if start after cohort end
    dplyr::filter(.data$date_1 <= .data$cohort_end_date) |>
    # correct end date if > cohort end
    dplyr::mutate(
      cohort_start_date = .data$date_1,
      cohort_end_date = dplyr::if_else(
        .data$cohort_end_date < .data$date_2,
        .data$cohort_end_date,
        .data$date_2
      )
    ) |>
    dplyr::select(dplyr::all_of(colnames(cohort))) |>
    dplyr::compute(name = newCohortName, temporary = FALSE)

  # Add reasons
  attritionReason <- newSet |>
    dplyr::pull(window) |>
    unique()
  for (win in attritionReason) {
    ids <- newSet |> dplyr::filter(.data$window == win) |> dplyr::pull(.data$cohort_definition_id)
    newCohort <- newCohort |>
      omopgenerics::recordCohortAttrition(
        reason = "Records within {win} days from cohort entry",
        cohortId = ids
      )
  }

  if (keepOriginalCohorts) {
    newCohort <- newCohort |>
      omopgenerics::newCohortTable(.softValidation = .softValidation)
    cdm <- omopgenerics::bind(newCohort, cohort, name = name)
  } else {
    cdm[[name]] <- newCohort |>
      dplyr::compute(name = name, temporary = FALSE) |>
      omopgenerics::newCohortTable(.softValidation = .softValidation)
  }

  addIndex(
    cohort = cdm[[name]],
    cols = c("subject_id", "cohort_start_date")
  )

  omopgenerics::dropSourceTable(cdm = cdm, name = dplyr::starts_with(prefix))

  return(cdm[[name]])
}

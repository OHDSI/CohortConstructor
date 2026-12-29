#' Restrict cohort on patient demographics
#'
#' @description
#' `requireDemographics()` filters cohort records, keeping only records where
#' individuals satisfy the specified demographic criteria. The criteria cover
#' age range (`ageRange`), sex (`sex`), minimum prior observation
#' (`minPriorObservation`), and minimum future observation
#' (`minFutureObservation`).
#'
#' @inheritParams cohortDoc
#' @inheritParams cohortIdModifyDoc
#' @inheritParams nameDoc
#' @inheritParams requireDemographicsDoc
#' @inheritParams atFirstDoc
#'
#' @return The cohort table with only records for individuals satisfying the
#' demographic requirements
#' @export
requireDemographics <- function(cohort,
                                cohortId = NULL,
                                indexDate = "cohort_start_date",
                                ageRange = list(c(0, 150)),
                                sex = c("Both"),
                                minPriorObservation = 0,
                                minFutureObservation = 0,
                                atFirst = FALSE,
                                name = tableName(cohort)) {
  lifecycle::deprecate_stop(
    when = "0.7.0",
    what = "requireDemographics()",
    details = c(
      i = "Use `requireAge()`, `requireSex()`, `requirePriorObservation()`, and/or `requireFutureObservation()` in a pipeline instead"
    )
  )
}

#' Trim cohort on patient demographics
#'
#' @description
#' `trimDemographics()` resets the cohort start and end dates and filters
#' records so that the specified demographic criteria (age range, sex, minimum
#' prior observation, and minimum future observation) are satisfied.
#'
#' @inheritParams requireDemographics
#' @inheritParams cohortIdModifyDoc
#'
#' @return A `cohort_table` with trimmed `cohort_start_date` and
#'   `cohort_end_date` containing only records satisfying the
#'   demographic requirements, along with updated cohort settings and
#'   attrition. If `cohortId` is invalid or empty, a warning is issued
#'   and an empty `cohort_table` is returned.
#'
#' @export
trimDemographics <- function(cohort,
                             cohortId = NULL,
                             ageRange = NULL,
                             sex = NULL,
                             minPriorObservation = NULL,
                             minFutureObservation = NULL,
                             name = tableName(cohort)) {
  lifecycle::deprecate_stop(
    when = "0.7.0",
    what = "trimDemographics()",
    details = c(
      i = "Use `trimAge()`, `trimPriorObservation()`, `trimFutureObservation()`, and/or `requireSex()` in a pipeline instead"
    )
  )
}

#' Create cohorts based on patient demographics
#'
#' @description
#' `demographicsCohort()` creates a cohort table based on patient
#' characteristics. If and when an individual satisfies all the criteria they
#' enter the cohort. When they stop satisfying any of the criteria their
#' cohort entry ends.
#'
#' @inheritParams cdmDoc
#' @inheritParams nameDoc
#' @inheritParams requireDemographicsDoc
#'
#' @return A cohort table (a `cohort_table` object) stored in `cdm` under
#'   `name`.
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#'
#' cdm <- mockCohortConstructor()
#'
#' cohort <-  cdm |>
#'     demographicsCohort(name = "cohort3", ageRange = c(18,40), sex = "Male")
#'
#' attrition(cohort)
#'
#' # Can also create multiple demographic cohorts, and add minimum prior history requirements.
#'
#' cohort <- cdm |>
#'     demographicsCohort(name = "cohort4",
#'     ageRange = list(c(0, 19),c(20, 64),c(65, 150)),
#'     sex = c("Male", "Female", "Both"),
#'     minPriorObservation = 365)
#'
#'attrition(cohort)
#'}
demographicsCohort <- function(cdm,
                               name,
                               ageRange = NULL,
                               sex = NULL,
                               minPriorObservation = NULL) {

  lifecycle::deprecate_stop(
    when = "0.7.0",
    what = "demographicsCohort()",
    details = c(
      i = "Use `ageCohort()`, `requireSex()`, `stratifyBySex()`, and/or `trimPriorObservation()` in a pipeline instead"
    )
  )

  # initial checks
  name <- omopgenerics::validateNameArgument(name, validation = "warning")
  cdm <- omopgenerics::validateCdmArgument(cdm)

  cdm[[name]] <- cdm$observation_period |>
    dplyr::inner_join(
      cdm$person |>
        dplyr::select("person_id") |>
        dplyr::distinct(),
      by = "person_id"
    ) |>
    dplyr::select(
      "subject_id" = "person_id",
      "cohort_start_date" = "observation_period_start_date",
      "cohort_end_date" = "observation_period_end_date"
    ) |>
    dplyr::mutate("cohort_definition_id" = 1L) |>
    dplyr::compute(
      name = name,
      temporary = FALSE,
      logPrefix = "CohortConstructor_demographicsCohort_"
    ) |>
    omopgenerics::newCohortTable(
      cohortSetRef = dplyr::tibble(
        "cohort_definition_id" = 1L,
        "cohort_name" = "demographics"
      ),
      cohortAttritionRef = NULL,
      cohortCodelistRef = NULL,
      .softValidation = TRUE
    )

  if (!is.null(sex)) {
    omopgenerics::assertCharacter(sex, unique = TRUE)
    if (length(sex) == 0) {
      cli::cli_abort("`sex` cannot be empty.")
    }
    if (length(sex) == 1) {
      cdm[[name]] <- cdm[[name]] |>
        requireSex(sex = sex, name = name)
    } else {
      tablePrefix <- omopgenerics::tmpPrefix()
      tmpIds <- omopgenerics::uniqueTableName(tablePrefix)
      sexSet <- dplyr::tibble(
        "cohort_definition_id" = seq_along(sex),
        "cohort_name" = paste0("demographics_", seq_along(sex))
      )
      cdm <- omopgenerics::insertTable(
        cdm = cdm,
        name = tmpIds,
        table = dplyr::tibble("cohort_definition_id" = seq_along(sex))
      )
      cdm[[name]] <- cdm[[name]] |>
        dplyr::select(!"cohort_definition_id") |>
        dplyr::cross_join(cdm[[tmpIds]]) |>
        dplyr::relocate(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
        dplyr::compute(
          name = name,
          temporary = FALSE,
          logPrefix = "CohortConstructor_demographicsCohort_sex_"
        ) |>
        omopgenerics::newCohortTable(
          cohortSetRef = sexSet,
          cohortAttritionRef = NULL,
          cohortCodelistRef = NULL,
          .softValidation = TRUE
        )
      omopgenerics::dropSourceTable(cdm = cdm, name = dplyr::starts_with(tablePrefix))

      for (i in seq_along(sex)) {
        cdm[[name]] <- cdm[[name]] |>
          requireSex(sex = sex[i], cohortId = i, name = name)
      }
    }
  }

  if (!is.null(ageRange)) {
    cdm[[name]] <- cdm[[name]] |>
      trimAge(ageRange = ageRange, name = name)
  }

  if (!is.null(minPriorObservation)) {
    cdm[[name]] <- cdm[[name]] |>
      trimPriorObservation(minPriorObservation = minPriorObservation, name = name)
  }

  if (is.null(sex) && is.null(ageRange) && is.null(minPriorObservation)) {
    addIndex(
      cohort = cdm[[name]],
      cols = c("subject_id", "cohort_start_date")
    )
  }

  return(cdm[[name]])
}

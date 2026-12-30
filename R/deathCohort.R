#' Create cohort based on the death table
#'
#' @description
#' `deathCohort()` creates a cohort table named `name` in `cdm` from the
#' `death` table, using `person_id` as `subject_id` and `death_date` for both
#' `cohort_start_date` and `cohort_end_date`. The resulting cohort has
#' `cohort_definition_id = 1` and `cohort_name = "death_cohort"`, and is
#' restricted by standard cohort requirements via `fulfillCohortReqs()`
#' (without using records before observation). If `subsetCohort` is supplied,
#' records are inner-joined to subjects in that cohort table (and optionally
#' filtered to `subsetCohortId`). Finally, only the earliest death record per
#' `subject_id` is retained and attrition is recorded with `reason`.
#' @inheritParams cdmDoc
#' @inheritParams nameDoc
#' @param subsetCohort A length-1 character string referring to a cohort table
#'   containing individuals for whom cohorts will be
#'   generated. Only individuals in this table will appear
#'   in the generated cohort. If `NULL` (the default), no
#'   subsetting is applied.
#' @param subsetCohortId Optional. Specifies cohort IDs from the `subsetCohort`
#' table to include. If none are provided, all cohorts from the `subsetCohort`
#' are included.
#' @param reason `r reasonDoc("death")`
#'
#' @return A `cohort_table` object stored in `cdm` under `name` containing the
#'   death cohort.
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#'
#' cdm <- mockCohortConstructor()
#'
#' # Generate a death cohort
#' death_cohort <- deathCohort(cdm, name = "death_cohort")
#' death_cohort
#'
#' # Create a demographics cohort with age range and sex filters
#' cdm$my_cohort <- ageCohort(cdm, "my_cohort", c(50,100))
#' # Generate a death cohort, restricted to individuals in 'my_cohort'
#' death_cohort <- deathCohort(cdm, name = "death_cohort", subsetCohort = "my_cohort")
#' death_cohort |> attrition()
#' }
deathCohort <- function(
    cdm,
    name,
    subsetCohort = NULL,
    subsetCohortId = NULL,
    reason = "Death record") {

  name <- omopgenerics::validateNameArgument(name, validation = "warning")
  cdm <- omopgenerics::validateCdmArgument(cdm)
  omopgenerics::assertCharacter(subsetCohort, length = 1, null = TRUE)

  isSubsetCohortTable <- FALSE
  subsetPersonCol <- NULL
  if (!is.null(subsetCohort)) {
    omopgenerics::assertChoice(subsetCohort, choices = names(cdm), length = 1)
    isSubsetCohortTable <- inherits(cdm[[subsetCohort]], "cohort_table")

    if (isSubsetCohortTable) {
      omopgenerics::validateCohortArgument(cdm[[subsetCohort]])
      subsetCohortId <- omopgenerics::validateCohortIdArgument(
        {{ subsetCohortId }},
        cdm[[subsetCohort]],
        validation = "error"
      )
    } else {
      omopgenerics::assertClass(cdm[[subsetCohort]], "cdm_table")
      idCols <- intersect(c("person_id", "subject_id"), colnames(cdm[[subsetCohort]]))
      if (length(idCols) == 0) {
        cli::cli_abort(
          "`subsetCohort` must be a cohort table or a cdm table containing a `person_id` or `subject_id` column."
        )
      }
      subsetPersonCol <- idCols[1]
      if (!is.null(subsetCohortId)) {
        cli::cli_warn(
          "`subsetCohortId` is ignored because `subsetCohort` is a cdm table rather than a cohort table."
        )
        subsetCohortId <- NULL
      }
    }
  }

  if (is.null(subsetCohort)) {
    subsetCohort <- as.character(NA)
  }
  if (is.null(subsetCohortId)) {
    subsetCohortId <- as.numeric(NA)
  }

  cohortSetRef <- dplyr::tibble(
    "cohort_definition_id" = 1L,
    "cohort_name" = "death_cohort",
    "subset_cohort_table" = subsetCohort,
    "subset_cohort_id" = paste0(subsetCohortId, collapse = "; ")
  )

  reasons <- validateReason(
    reason = reason,
    len = 1L,
    cohort_name = cohortSetRef$cohort_name
  )

  cdm[[name]] <- cdm$death |>
    dplyr::mutate(cohort_definition_id = 1L) |>
    dplyr::select(
      "cohort_definition_id",
      "subject_id" = "person_id",
      "cohort_start_date" = "death_date",
      "cohort_end_date" = "death_date"
    ) |>
    dplyr::compute(temporary = FALSE, name = name)

  addIndex(
    cohort = cdm[[name]],
    cols = c("subject_id", "cohort_start_date")
  )

  cli::cli_inform(c("i" = "Applying cohort requirements."))
  cdm[[name]] <- fulfillCohortReqs(
    cdm, name,
    useRecordsBeforeObservation = FALSE,
    type = "start",
    recordAttrition = FALSE
  )

  if (!is.na(subsetCohort)) {
    if (isSubsetCohortTable) {
      subsetTbl <- cdm[[subsetCohort]]
      if (any(!is.na(subsetCohortId))) {
        subsetTbl <- subsetTbl |>
          dplyr::filter(.data$cohort_definition_id %in% .env$subsetCohortId)
      }
      cdm[[name]] <- cdm[[name]] |>
        dplyr::inner_join(
          subsetTbl |>
            dplyr::select("subject_id"),
          by = c("subject_id")
        ) |>
        dplyr::compute(
          name = name,
          temporary = FALSE,
          overwrite = TRUE
        )
    } else {
      cdm[[name]] <- cdm[[name]] |>
        dplyr::inner_join(
          cdm[[subsetCohort]] |>
            dplyr::select("subject_id" = dplyr::all_of(subsetPersonCol)) |>
            dplyr::distinct(),
          by = c("subject_id")
        ) |>
        dplyr::compute(
          name = name,
          temporary = FALSE,
          overwrite = TRUE
        )
    }
  }

  cdm[[name]] <- cdm[[name]] |>
    dplyr::group_by(.data$subject_id) |>
    dplyr::arrange(.data$cohort_start_date) |>
    dplyr::filter(dplyr::row_number() == 1) |>
    dplyr::select(
      "cohort_definition_id", "subject_id", "cohort_start_date",
      "cohort_end_date"
    ) |>
    dplyr::ungroup() |>
    dplyr::compute(
      name = name,
      temporary = FALSE,
      overwrite = TRUE
    )

  cdm[[name]] <- finaliseConceptCohort(
    cdm = cdm,
    name = name,
    cohortSet = cohortSetRef,
    reasons = reasons,
    cohortCodelist = NULL,
    empty = FALSE
  )

  cli::cli_inform(c("v" = "Cohort {.strong {name}} created."))

  return(cdm[[name]])
}

#' Create measurement-based cohorts
#'
#' @description
#' `measurementCohort()` creates cohorts based on patient records from the
#' measurement or observation tables. It extends the function
#' `conceptCohort()` by allowing users to specify measurement values
#' associated with those records.
#'
#' This function supports both concept-based and value-based filtering:
#'
#' * Either `valueAsConcept` or `valueAsNumber` must be provided.
#' * If one of them is specified (not NULL), only records that satisfy that
#' filter will be included.
#' * If both are provided, records that meet _either_ filter will be included.
#'
#' @inheritParams cdmDoc
#' @inheritParams conceptSetDoc
#' @inheritParams nameDoc
#' @inheritParams baseCohortDoc
#' @param valueAsConcept A named list defining cohorts based on measurement
#' values as concept IDs. Each element name defines the name of cohort to
#' create, and its value is a vector of concept IDs used to filter measurements
#' by `value_as_concept_id`. If `NULL`, no filtering is applied on
#' `value_as_concept_id`.
#' @param valueAsNumber A named list defining cohorts based on numeric
#' measurement ranges.
#' Each list element should contain one or more numeric vectors of length two,
#' specifying the allowed range(s) for the measurement value.
#' If the numeric vector is named, the name should correspond to the
#' `unit_concept_id` that will be used for that range.
#' @param tableName Character vector specifying which OMOP tables to use. Accepts
#'   "measurement", "observation", or both. Defaults to `NULL`.
#' @param reason `r reasonDoc("measurement")`
#'
#' @return A `cohort_table` object stored in `cdm` under `name`, containing
#'   the cohort set, attrition, and codelist attributes.
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' library(omock)
#' library(dplyr)
#'
#' cdm <- mockVocabularyTables(concept = tibble(
#'   concept_id = c(4326744, 4298393, 45770407, 8876, 4124457),
#'   concept_name = c("Blood pressure", "Systemic blood pressure",
#'                    "Baseline blood pressure", "millimeter mercury column",
#'                    "Normal range"),
#'   domain_id = "Measurement",
#'   vocabulary_id = c("SNOMED", "SNOMED", "SNOMED", "UCUM", "SNOMED"),
#'   standard_concept = "S",
#'   concept_class_id = c("Observable Entity", "Observable Entity",
#'                        "Observable Entity", "Unit", "Qualifier Value"),
#'   concept_code = NA_character_,
#'   valid_start_date = as.Date(NA_character_),
#'   valid_end_date = as.Date(NA_character_),
#'   invalid_reason = NA_character_
#' )) |>
#'   mockCdmFromTables(tables = list(
#'     measurement = tibble(
#'       measurement_id = 1:4L,
#'       person_id = c(1L, 1L, 2L, 3L),
#'       measurement_concept_id = c(4326744L, 4298393L, 4298393L, 45770407L),
#'       measurement_date = as.Date(c("2000-07-01", "2000-12-11", "2002-09-08", "2015-02-19")),
#'       measurement_type_concept_id = 0L,
#'       value_as_number = c(100, 125, NA, NA),
#'       value_as_concept_id = c(0L, 0L, 0L, 4124457L),
#'       unit_concept_id = c(8876L, 8876L, 0L, 0L)
#'    )
#'  ))
#'
#' # create one cohort of blood pressure measurements indicating normal levels
#' cdm$cohort <- measurementCohort(
#'   cdm = cdm,
#'   name = "cohort",
#'   conceptSet = list("blood_pressure" = c(4326744, 4298393, 45770407)),
#'   valueAsConcept = list("normal_blood_preassure" = c(4124457)),
#'   valueAsNumber = list("normal_blood_preassure" = list("8876" = c(70, 120))),
#'   useRecordsBeforeObservation = FALSE
#' )
#'
#' cdm$cohort
#'
#' # create two cohorts of blood preassure measurements, one with results
#' # indicating normal blood pressure and the other inidcating high
#'
#' cdm$cohort2 <- measurementCohort(
#'   cdm = cdm,
#'   name = "cohort2",
#'   conceptSet = list("blood_pressure" = c(4326744, 4298393, 45770407)),
#'   valueAsConcept = list(
#'     "normal_blood_pressure" = 4124457,
#'     "high_blood_pressure" = 4328749
#'   ),
#'   valueAsNumber = list(
#'     "normal_blood_pressure" = list("8876" = c(70, 120)),
#'     "high_blood_pressure" = list("8876" = c(121, 200))
#'   ),
#'   useRecordsBeforeObservation = TRUE
#' )
#'
#' cdm$cohort2 |> settings()
#'
#' }
measurementCohort <- function(cdm,
                              conceptSet,
                              name,
                              valueAsConcept = NULL,
                              valueAsNumber = NULL,
                              tableName = NULL,
                              typeConceptId = NULL,
                              useRecordsBeforeObservation = FALSE,
                              useSourceFields = FALSE,
                              subsetCohort = NULL,
                              subsetCohortId = NULL,
                              reason = "Measurement: {cohort_name}") {
  # initial input validation
  name <- omopgenerics::validateNameArgument(name, validation = "warning")
  cdm <- omopgenerics::validateCdmArgument(cdm)
  conceptSet <- omopgenerics::validateConceptSetArgument(conceptSet, cdm)
  if (length(conceptSet) > 1) cli::cli_abort("Only one codelist in `conceptSet` is allowed.")
  if (length(valueAsConcept) == 0 & length(valueAsNumber) == 0) {
    cli::cli_abort("Measurement values must be specified. For a cohort based on measurements without filtering use `conceptCohort`.")
  }
  validateValueAsConcept(valueAsConcept)
  validateValueAsNumber(valueAsNumber)
  omopgenerics::assertLogical(useSourceFields, length = 1)
  omopgenerics::assertLogical(useRecordsBeforeObservation, length = 1)
  omopgenerics::assertCharacter(subsetCohort, length = 1, null = TRUE)
  omopgenerics::assertNumeric(typeConceptId, integerish = TRUE, null = TRUE)

  isSubsetCohortTable <- FALSE
  subsetPersonCol <- NULL
  if (!is.null(subsetCohort)) {
    omopgenerics::assertChoice(subsetCohort, choices = names(cdm), length = 1)
    isSubsetCohortTable <- inherits(cdm[[subsetCohort]], "cohort_table")

    if (isSubsetCohortTable) {
      subsetCohort <- omopgenerics::validateCohortArgument(cdm[[subsetCohort]])
      subsetCohortId <- omopgenerics::validateCohortIdArgument(
        {{ subsetCohortId }}, subsetCohort, validation = "warning"
      )
    } else {
      subsetCohort <- cdm[[subsetCohort]]
      omopgenerics::assertClass(subsetCohort, "cdm_table")
      idCols <- intersect(c("person_id", "subject_id"), colnames(subsetCohort))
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
  omopgenerics::assertChoice(tableName, choices = c("measurement", "observation"), null = TRUE)
  tableName <- validateTable(tableName)

  cohortSet <- measurementConceptSet(valueAsNumber, valueAsConcept, cdm)
  conceptSetName <- if (length(conceptSet) == 0) "" else names(conceptSet)
  reasons <- validateReason(
    reason = reason,
    len = nrow(cohortSet),
    cohort_name = cohortSet$cohort_name,
    concept_set = rep(conceptSetName, nrow(cohortSet))
  )

  # empty concept set
  if (length(conceptSet) == 0) {
    cli::cli_inform(c("i" = "Empty codelist provided, returning empty cohort"))
    return(finaliseConceptCohort(
      cdm = cdm,
      name = name,
      cohortSet = cohortSet,
      reasons = reasons,
      empty = TRUE
    ))
  }

  cohortCodelist <- conceptSetToCohortCodelist(
    rep(conceptSet, nrow(cohortSet)) |> rlang::set_names(cohortSet$cohort_name)
  ) |>
    dplyr::mutate(codelist_name = names(conceptSet))

  # empty typeConceptId
  if (length(typeConceptId) == 0 & !is.null(typeConceptId)) {
    cli::cli_inform(c("i" = "Empty `typeConceptId` provided, returning empty cohort"))
    return(finaliseConceptCohort(
      cdm = cdm,
      name = name,
      cohortSet = cohortSet,
      reasons = reasons,
      cohortCodelist = cohortCodelist,
      empty = TRUE
    ))
  }

  # attributes
  tablePref <- omopgenerics::tmpPrefix()
  on.exit(omopgenerics::dropSourceTable(cdm = cdm, name = dplyr::starts_with(tablePref)))
  tableCohortCodelist <- omopgenerics::uniqueTableName(prefix = tablePref)
  tableCohortSet <- omopgenerics::uniqueTableName(prefix = tablePref)
  tempCodelist <- conceptSetToCohortCodelist(conceptSet)
  cdm <- uploadCohortCodelistToCdm(
    cdm = cdm,
    cohortCodelist = tempCodelist,
    tableCohortCodelist = tableCohortCodelist,
    tableName = tableName
  )
  cdm <- omopgenerics::insertTable(
    cdm = cdm,
    name = tableCohortSet,
    table = cohortSet
  )
  addIndex(
    cohort = cdm[[tableCohortCodelist]],
    cols = "concept_id"
  )

  # subsetCohort
  if (!is.null(subsetCohort)) {
    subsetName <- omopgenerics::uniqueTableName(prefix = tablePref)
    if (isSubsetCohortTable) {
      subsetIndividuals <- subsetCohort |>
        dplyr::filter(.data$cohort_definition_id %in% .env$subsetCohortId) |>
        dplyr::distinct(.data$subject_id)
    } else {
      subsetIndividuals <- subsetCohort |>
        dplyr::select("subject_id" = dplyr::all_of(subsetPersonCol)) |>
        dplyr::distinct()
    }

    subsetIndividuals <- subsetIndividuals |>
      dplyr::compute(
        name = subsetName,
        temporary = FALSE,
        logPrefix = "CohortConstructor_measurementCohort_subsetCohort_"
      )

    if (omopgenerics::isTableEmpty(subsetIndividuals)) {
      msg <- if (isSubsetCohortTable) {
        "There are no individuals in the `subsetCohort` and `subsetCohortId` provided. Returning empty cohort."
      } else {
        "There are no individuals in the `subsetCohort` table provided. Returning empty cohort."
      }
      cli::cli_warn(msg)
      return(finaliseConceptCohort(
        cdm = cdm,
        name = name,
        cohortSet = cohortSet,
        reasons = reasons,
        cohortCodelist = cohortCodelist,
        empty = TRUE
      ))
    }

    addIndex(
      cohort = subsetIndividuals,
      cols = "subject_id",
      unique = TRUE
    )
  } else {
    subsetIndividuals <- NULL
  }

  # get cohort entries from omop records
  cdm[[name]] <- unerafiedConceptCohort(
    cdm = cdm,
    conceptSet = conceptSet,
    cohortSet = cohortSet,
    cohortCodelist = cohortCodelist,
    tableCohortCodelist = tableCohortCodelist,
    name = name,
    extraCols = c("value_as_number", "value_as_concept_id", "unit_concept_id"),
    exit = "event_start_date",
    typeConceptId = typeConceptId,
    useSourceFields = useSourceFields,
    subsetIndividuals = subsetIndividuals,
    tablePrefix = tablePref
  )

  if (omopgenerics::isTableEmpty(cdm[[name]])) {
    cli::cli_inform(c("i" = "No table could be subsetted, returning empty cohort."))
    return(finaliseConceptCohort(
      cdm = cdm,
      name = name,
      cohortSet = cohortSet,
      reasons = reasons,
      cohortCodelist = cohortCodelist,
      empty = TRUE
    ))
  }

  cli::cli_inform(c("i" = "Applying measurement requirements."))
  mutateExpr <- getMutateExpression(cohortSet, valueAsConcept, valueAsNumber)
  cdm[[name]] <- cdm[[name]] |>
    dplyr::mutate(!!!mutateExpr) |>
    dplyr::compute(
      name = name, temporary = FALSE,
      logPrefix = "CohortConstructor_measurementCohort_mutate_"
    ) |>
    tidyr::pivot_longer(cols = cohortSet$cohort_name, names_to = "cohort_name") |>
    dplyr::select(!c("value_as_number", "value_as_concept_id", "unit_concept_id", "cohort_definition_id")) |>
    dplyr::inner_join(cdm[[tableCohortSet]], by = "cohort_name") |>
    dplyr::filter(.data$value == TRUE) |>
    dplyr::compute(
      name = name, temporary = FALSE,
      logPrefix = "CohortConstructor_measurementCohort_filter_"
    )

  if (omopgenerics::isTableEmpty(cdm[[name]])) {
    cli::cli_warn(
      "There are no subjects with the specified value_as_concept_id or value_as_number."
    )
    cli::cli_inform(c("i" = "No table could be subsetted, returning empty cohort."))
    return(finaliseConceptCohort(
      cdm = cdm,
      name = name,
      cohortSet = cohortSet,
      reasons = reasons,
      cohortCodelist = cohortCodelist,
      empty = TRUE
    ))
  }

  cli::cli_inform(c("i" = "Getting records in observation."))
  addIndex(
    cohort = cdm[[name]],
    cols = c("subject_id", "cohort_start_date")
  )
  cdm[[name]] <- fulfillCohortReqs(
    cdm, name,
    useRecordsBeforeObservation = useRecordsBeforeObservation,
    type = "start",
    recordAttrition = FALSE
  )

  cdm[[name]] <- cdm[[name]] |>
    dplyr::select(
      "cohort_definition_id",
      "subject_id",
      "cohort_start_date",
      "cohort_end_date"
    ) |>
    dplyr::distinct() |>
    dplyr::compute(
      name = name, temporary = FALSE,
      logPrefix = "CohortConstructor_measurementCohort_distinct_"
    )

  cli::cli_inform(c("i" = "Creating cohort attributes."))
  cdm[[name]] <- finaliseConceptCohort(
    cdm = cdm,
    name = name,
    cohortSet = cohortSet,
    reasons = reasons,
    cohortCodelist = cohortCodelist,
    empty = FALSE
  )

  cli::cli_inform(c("v" = "Cohort {.strong {name}} created."))

  return(cdm[[name]])
}

getMutateExpression <- function(cohortSet, valueAsConcept, valueAsNumber) {
  exprMutate <- NULL
  for (cohortName in cohortSet$cohort_name) {
    cohortFilter <- character()
    numberFilter <- valueAsNumber[[cohortName]]
    conceptFilter <- valueAsConcept[[cohortName]]

    # numeric filter
    if (!is.null(numberFilter)) {
      for (ii in seq_along(numberFilter)) {
        if (!is.null(names(numberFilter)[ii])) {
          if (is.infinite(numberFilter[[ii]][2])) {
            cohortFilter[ii] <- glue::glue(
              "(.data$unit_concept_id %in% {as.integer(names(numberFilter)[ii])} &
      .data$value_as_number >= {numberFilter[[ii]][1]})"
            )
          } else {
            cohortFilter[ii] <- glue::glue(
              "(.data$unit_concept_id %in% {as.integer(names(numberFilter)[ii])} &
      .data$value_as_number >= {numberFilter[[ii]][1]} &
      .data$value_as_number <= {numberFilter[[ii]][2]})"
            )
          }
        } else {
          if (is.infinite(numberFilter[[ii]][2])) {
            cohortFilter[ii] <- glue::glue(
              "(.data$value_as_number >= {numberFilter[[ii]][1]})"
            )
          } else {
            cohortFilter[ii] <- glue::glue(
              "(.data$value_as_number >= {numberFilter[[ii]][1]} &
          .data$value_as_number <= {numberFilter[[ii]][2]})"
            )
          }
        }
      }
    } else {
      ii <- 0
    }
    # concept filter
    if (!is.null(valueAsConcept)) {
      cohortFilter[ii + 1] <- glue::glue(".data$value_as_concept_id %in% c({paste0(conceptFilter, collapse = ', ')})")
    }
    # union
    exprMutate <- c(exprMutate, paste0("dplyr::if_else(", paste0(cohortFilter, collapse = " | "), ", TRUE, FALSE)"))
  }

  return(exprMutate |> rlang::parse_exprs() |> rlang::set_names(cohortSet$cohort_name))
}

measurementConceptSet <- function(valueAsNumber, valueAsConcept, cdm) {
  cohortNames <- unique(c(names(valueAsNumber), names(valueAsConcept))) |> sort()
  cohortSettings <- dplyr::tibble(
    "cohort_definition_id" = as.integer(1:length(cohortNames)),
    "cohort_name" = cohortNames,
    "cdm_version" = attr(cdm, "cdm_version"),
    "vocabulary_version" = CodelistGenerator::vocabularyVersion(cdm)
  )

  if (!is.null(valueAsNumber)) {

    valueAsNumberNamed <- purrr::keep(valueAsNumber, is_named)
    valueAsNumberUnamed <- purrr::discard(valueAsNumber, is_named)

    settingsValueAsNumber <- list()
    if (!is.null(valueAsNumberNamed)) {
      settingsValueAsNumber[["named"]] <- tibble::enframe(valueAsNumberNamed,
                                                          name = "cohort_name",
                                                          value = "measurement_value_as_number") |>
        dplyr::mutate(
          measurement_value_as_number = purrr::map_chr(
            .data$measurement_value_as_number,
            ~ {
              purrr::imap_chr(.x, ~ paste0("Concept ID ", .y, ": ",
                                           paste(.x, collapse = " to "))) |>
                paste(collapse = "; ")
            }
          ))
    }
    if (!is.null(valueAsNumberUnamed)) {
      settingsValueAsNumber[["unnamed"]] <- tibble::enframe(valueAsNumberUnamed,
                                                            name = "cohort_name",
                                                            value = "measurement_value_as_number") |>
        dplyr::mutate(measurement_value_as_number = purrr::map_chr(
          .data$measurement_value_as_number, ~ paste(.x, collapse = "; "))) |>
        dplyr::mutate(
          measurement_value_as_number = stringr::str_remove_all(.data$measurement_value_as_number, "c\\(|\\)"),
          measurement_value_as_number = stringr::str_replace_all(.data$measurement_value_as_number, ",\\s*", " to ")
        )
    }
    settingsValueAsNumber <- dplyr::bind_rows(settingsValueAsNumber)

    cohortSettings <- cohortSettings |>
      dplyr::left_join(settingsValueAsNumber,
                       by = "cohort_name")
  }

  if (!is.null(valueAsConcept)) {
    cohortSettings <- cohortSettings |>
      dplyr::left_join(tibble::enframe(valueAsConcept,
                                       name = "cohort_name",
                                       value = "measurement_value_as_concept") |>
                         dplyr::mutate(measurement_value_as_concept = purrr::map_chr(
                           .data$measurement_value_as_concept, ~ paste(.x, collapse = "; "))),
                       by = "cohort_name")
  }

  cohortSettings
}

is_named <- function(x) {
  !is.null(names(x)) && any(names(x) != "")
}

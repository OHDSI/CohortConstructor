#' Create cohorts based on a concept set
#'
#' @description
#' `conceptCohort()` creates a cohort table from patient records from the
#' clinical tables in the OMOP CDM.
#'
#' The following tables are currently supported for creating concept
#' cohorts:
#' * condition_occurrence
#' * device_exposure
#' * drug_exposure
#' * measurement
#' * observation
#' * procedure_occurrence
#' * visit_occurrence
#'
#' Cohort duration is based on record start and end (e.g.
#' condition_start_date and condition_end_date for records coming
#' from the condition_occurrence tables). So that the resulting table
#' satisfies the requirements of an OMOP CDM cohort table:
#' * Cohort entries will not overlap. Overlapping records will be
#' combined based on the overlap argument.
#' * Cohort entries will not go out of observation. If a record starts
#' outside of an observation period it will be silently ignored unless
#' `useRecordsBeforeObservation` is `TRUE`. If a record ends outside
#' of an observation period it will be trimmed so as to end at the
#' preceding observation period end date.
#'
#' @inheritParams cdmDoc
#' @inheritParams conceptSetDoc
#' @inheritParams nameDoc
#' @inheritParams baseCohortDoc
#' @param exit How the cohort end date is defined. Can be either
#'   `"event_end_date"` (default) or `"event_start_date"`.
#' @param overlap How to deal with overlapping records. In all cases cohort
#'   start is set as the earliest start date. If `"merge"`
#'   (default), cohort end is the latest end date (or duplicate
#'   records are dropped when `exit = "event_start_date"`). If
#'   `"extend"`, cohort end date is set by adding together the
#'   total days from each of the overlapping records.
#' @param tableName Character vector with names of OMOP tables to search for
#'   records of the concepts provided. If `NULL` (default), each
#'   concept is searched in its assigned domain in the `concept`
#'   table.
#' @param reason `r reasonDoc("concept")`
#'
#' @export
#'
#' @return A `cohort_table` object (`cdm[[name]]`) containing columns
#'   `cohort_definition_id`, `subject_id`, `cohort_start_date`, and
#'   `cohort_end_date`, along with cohort attributes (set, attrition,
#'   and codelist). Returns an empty `cohort_table` if no matching
#'   records are found or if `conceptSet`, `typeConceptId`, or the
#'   filtered `subsetCohort` is empty.
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#'
#' cdm$cohort <- conceptCohort(cdm = cdm, conceptSet = list(a = 444074), name = "cohort")
#'
#' cdm$cohort |>
#'   attrition()
#'
#' # Create a cohort based on a concept set. The cohort exit is set to the event start date.
#' # If two records overlap, the cohort end date is set as the sum of the duration of
#' # all overlapping records. Only individuals included in the existing `cohort` will be considered.
#'
#' conceptSet <- list(
#'   "nitrogen" = c(35604434, 35604439),
#'   "potassium" = c(40741270, 42899580, 44081436)
#' )
#'
#' cdm$study_cohort <- conceptCohort(cdm = cdm,
#'                                   conceptSet = conceptSet,
#'                                   name = "study_cohort",
#'                                   exit = "event_start_date",
#'                                   overlap = "extend",
#'                                   subsetCohort = "cohort")
#'
#' cdm$study_cohort |>
#'   attrition()
#' }
conceptCohort <- function(cdm,
                          conceptSet,
                          name,
                          exit = "event_end_date",
                          overlap = "merge",
                          tableName = NULL,
                          typeConceptId = NULL,
                          useRecordsBeforeObservation = FALSE,
                          useSourceFields = FALSE,
                          subsetCohort = NULL,
                          subsetCohortId = NULL,
                          reason = "Concept set: {concept_set}") {

  # initial input validation
  name <- omopgenerics::validateNameArgument(name, validation = "warning")
  cdm <- omopgenerics::validateCdmArgument(cdm)
  conceptSet <- omopgenerics::validateConceptSetArgument(conceptSet, cdm)
  omopgenerics::assertChoice(exit, c("event_start_date", "event_end_date"))
  omopgenerics::assertChoice(overlap, c("merge", "extend"), length = 1)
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
  tableName <- validateTable(tableName)

  # prefix for names
  tmpPref <- omopgenerics::tmpPrefix()
  on.exit(omopgenerics::dropSourceTable(cdm = cdm, name = dplyr::starts_with(tmpPref)))

  # empty concept set
  cohortSet <- conceptSetToCohortSet(conceptSet, cdm)
  if (length(conceptSet) == 0) {
    omopgenerics::assertCharacter(reason, minNumCharacter = 1)
    cli::cli_inform(c("i" = "Empty codelist provided, returning empty cohort"))
    return(finaliseConceptCohort(
      cdm = cdm,
      name = name,
      cohortSet = cohortSet,
      empty = TRUE
    ))
  }

  reasons <- validateReason(
    reason = reason,
    len = nrow(cohortSet),
    concept_set = cohortSet$cohort_name
  )

  # codelist attribute
  cohortCodelist <- conceptSetToCohortCodelist(conceptSet)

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

  tableCohortCodelist <- omopgenerics::uniqueTableName(prefix = tmpPref)
  cdm <- uploadCohortCodelistToCdm(
    cdm = cdm,
    cohortCodelist = cohortCodelist,
    tableCohortCodelist = tableCohortCodelist,
    tableName = tableName
  )

  addIndex(
    cohort = cdm[[tableCohortCodelist]],
    cols = "concept_id"
  )

  # subsetCohort
  if (!is.null(subsetCohort)) {
    subsetName <- omopgenerics::uniqueTableName(prefix = tmpPref)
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
        logPrefix = "CohortConstructor_conceptCohort_subsetCohort_"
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

  # report codes from unsupported domains
  reportConceptsFromUnsopportedDomains(
    cdm = cdm,
    tableCohortCodelist = tableCohortCodelist,
    supportedDomains = domainsData$domain_id
  )

  # get cohort entries from omop records
  cdm[[name]] <- unerafiedConceptCohort(
    cdm = cdm,
    conceptSet = conceptSet,
    cohortSet = cohortSet,
    cohortCodelist = cohortCodelist,
    tableCohortCodelist = tableCohortCodelist,
    name = name,
    extraCols = NULL,
    exit = exit,
    typeConceptId = typeConceptId,
    useSourceFields = useSourceFields,
    subsetIndividuals = subsetIndividuals,
    tablePrefix = tmpPref
  )

  cdm[[tableCohortCodelist]] <- NULL

  if (omopgenerics::isTableEmpty(cdm[[name]])) {
    cli::cli_inform(c("i" = "No cohort entries found, returning empty cohort table."))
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
    cohort = cdm[[name]],
    cols = c("subject_id", "cohort_start_date")
  )

  cli::cli_inform(c("i" = "Applying cohort requirements."))
  cdm[[name]] <- fulfillCohortReqs(
    cdm = cdm,
    name = name,
    useRecordsBeforeObservation = useRecordsBeforeObservation,
    recordAttrition = FALSE
  )

  if (overlap == "merge") {
    if (exit == "event_end_date") {
      cli::cli_inform(c("i" = "Merging overlapping records."))
      cdm[[name]] <- cdm[[name]] |>
        joinOverlap(name = name)
    } else if (exit == "event_start_date") {
      cli::cli_inform(c("i" = "Dropping duplicated records."))
      cdm[[name]] <- cdm[[name]] |>
        dplyr::distinct(
          .data$cohort_definition_id, .data$subject_id, .data$cohort_start_date,
          .data$cohort_end_date
        ) |>
        dplyr::compute(name = name)
    }
  }

  if (overlap == "extend") {
    cli::cli_inform(c("i" = "Adding overlapping records."))
    cdm[[name]] <- cdm[[name]] |>
      extendOverlap(name = name)

    # adding days might mean we no longer satisfy cohort requirements
    cli::cli_inform(c("i" = "Re-applying cohort requirements."))
    cdm[[name]] <- fulfillCohortReqs(
      cdm = cdm,
      name = name,
      useRecordsBeforeObservation = useRecordsBeforeObservation,
      recordAttrition = FALSE
    )
  }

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


# get concept cohort with each entry a concept record
# note, entries may overlap, be out of observation, etc
# we can keep extra columns from the omop tables (to use for measurement cohort etc)
unerafiedConceptCohort <- function(cdm,
                                   conceptSet,
                                   cohortSet,
                                   cohortCodelist,
                                   tableCohortCodelist,
                                   name,
                                   extraCols,
                                   exit,
                                   typeConceptId,
                                   useSourceFields,
                                   subsetIndividuals,
                                   tablePrefix) {

  domains <- sort(cdm[[tableCohortCodelist]] |>
                    dplyr::select("domain_id") |>
                    dplyr::distinct() |>
                    dplyr::pull())

  tableRef <- domainsData |>
    dplyr::filter(.data$domain_id %in% .env$domains)

  cohorts <- list()
  workingTblNames <- paste0(
    tablePrefix,
    omopgenerics::uniqueTableName(),
    "_",
    seq_along(tableRef$domain_id)
  )
  for (k in seq_along(tableRef$domain_id)) {

    table <- tableRef$table[k]
    domain <- tableRef$domain_id[k]
    n <- cdm[[tableCohortCodelist]] |>
      dplyr::filter(.data$domain_id %in% .env$domain) |>
      dplyr::tally() |>
      dplyr::pull()

    if (table %in% names(cdm)) {
      nameK <- paste(workingTblNames[k])
      start <- tableRef$start[k]
      if (exit == "event_start_date") {
        end <- start
      } else {
        end <- tableRef$end[k]
      }
      cli::cli_inform(
        c("i" = "Subsetting table {.strong {table}} using {n} concept{?s} with domain: {.strong {domain}}.")
      )

      ## Get standard
      concept <- tableRef$concept[k]
      tempCohort <- getDomainCohort(
        cdm, table, concept, start, end, extraCols, tableCohortCodelist,
        domain, nameK, typeConceptId, subsetIndividuals, tablePrefix
      )
      ## Get source
      if (isTRUE(useSourceFields)) {
        concept <- tableRef$source[k]
        tempCohort <- tempCohort |>
          dplyr::union_all(
            getDomainCohort(
              cdm, table, concept, start, end, extraCols, tableCohortCodelist,
              domain, nameK, typeConceptId, subsetIndividuals, tablePrefix, TRUE
            )
          ) |>
          dplyr::compute(name = nameK, temporary = FALSE,
                         logPrefix = "CohortConstructor_conceptCohort_domainCohort_")
      }

      if (!omopgenerics::isTableEmpty(tempCohort)) {
        cohorts[[k]] <- tempCohort
      }
    } else {
      cli::cli_warn(
        c("x" = "Domain {.strong {domain}} ({n} concept{?s}) excluded because table {table} is not present in the cdm.")
      )
    }
  }

  cohorts <- cohorts |>
    purrr::discard(is.null)

  if (length(cohorts) == 0) {
    cdm <- omopgenerics::emptyCohortTable(cdm = cdm, name = name)
    return(cdm[[name]])
  }

  cli::cli_inform(c("i" = "Combining tables."))
  cohort <- Reduce(dplyr::union_all, cohorts) |>
    dplyr::select(dplyr::any_of(c(
      "cohort_definition_id",
      "subject_id",
      "cohort_start_date",
      "cohort_end_date",
      extraCols
    ))) |>
    dplyr::mutate(cohort_end_date = dplyr::coalesce(.data$cohort_end_date, .data$cohort_start_date)) |>
    dplyr::compute(name = name, temporary = FALSE,
                   logPrefix = "CohortConstructor_conceptCohort_reduce_")

  return(cohort)
}

fulfillCohortReqs <- function(cdm,
                              name,
                              useRecordsBeforeObservation,
                              type = "start_end",
                              recordAttrition = TRUE) {

  # start by inner join with observation to use indexes
  cdm[[name]] <- cdm[[name]] |>
    dplyr::left_join(
      cdm$observation_period |>
        dplyr::select(
          "person_id",
          "observation_period_id",
          "observation_period_start_date",
          "observation_period_end_date"
        ),
      by = c("subject_id" = "person_id")
    ) |>
    dplyr::compute(temporary = FALSE, name = name,
                   logPrefix = "CohortConstructor_fulfillCohortReqs_observationJoin_")

  if (useRecordsBeforeObservation) {
    cdm[[name]] <- cdm[[name]] |>
      dplyr::mutate(
        not_in_observation_start = dplyr::if_else(
          .data$observation_period_start_date <= .data$cohort_start_date &
            .data$observation_period_end_date >= .data$cohort_start_date,
          0L, 1L
        ),
        in_observation_end = dplyr::if_else(
          .data$observation_period_start_date <= .data$cohort_end_date &
            .data$observation_period_end_date >= .data$cohort_end_date,
          1L, 0L
        ),
        days_start_obs = clock::date_count_between(
          start = .data$cohort_start_date,
          end = .data$observation_period_start_date,
          precision = "day"
        ),
        days_start_obs = dplyr::if_else(.data$days_start_obs < 0, NA_real_, .data$days_start_obs)
      ) |>
      dplyr::group_by(.data$cohort_definition_id, .data$subject_id, .data$cohort_start_date, .data$cohort_end_date) |>
      # which records to trim
      dplyr::mutate(
        outside_observation = (sum(.data$not_in_observation_start, na.rm = TRUE) == dplyr::n()),
        min_days_start = min(.data$days_start_obs, na.rm = TRUE),
        trim_record =
          .data$outside_observation == TRUE &
          .data$days_start_obs == .data$min_days_start &
          !is.na(.data$days_start_obs)
      ) |>
      dplyr::ungroup() |>
      dplyr::mutate(
        cohort_start_date = dplyr::if_else(
          .data$trim_record == TRUE,
          .data$observation_period_start_date,
          .data$cohort_start_date
        ),
        cohort_end_date = dplyr::if_else(
          .data$trim_record == TRUE & .data$in_observation_end == 0L,
          dplyr::if_else(
            .data$cohort_end_date > .data$observation_period_end_date,
            .data$observation_period_end_date,
            .data$observation_period_start_date
          ),
          .data$cohort_end_date
        )
      ) |>
      dplyr::select(!dplyr::any_of(c(
        "not_in_observation_start", "in_observation_end", "outside_observation",
        "days_start_obs", "trim_record", "min_days_start"
      ))) |>
      dplyr::compute(
        temporary = FALSE, name = name,
        logPrefix = "CohortConstructor_fulfillCohortReqs_trimRecords_"
      )
  }

  cdm[[name]] <- cdm[[name]] |>
    dplyr::filter(
      !is.na(.data$cohort_start_date),
      .data$cohort_start_date >= .data$observation_period_start_date,
      .data$cohort_start_date <= .data$observation_period_end_date
    ) |>
    dplyr::mutate(
      cohort_end_date = dplyr::if_else(
        .data$observation_period_end_date >= .data$cohort_end_date,
        .data$cohort_end_date,
        .data$observation_period_end_date
      )
    ) |>
    dplyr::select(
      "cohort_definition_id",
      "subject_id",
      "cohort_start_date",
      "cohort_end_date"
    ) |>
    dplyr::compute(
      temporary = FALSE, name = name,
      logPrefix = "CohortConstructor_fulfillCohortReqs_useRecordsBeforeObservation_"
    )

  if (isTRUE(recordAttrition)) {
    cdm[[name]] <- cdm[[name]] |>
      omopgenerics::recordCohortAttrition(reason = "Record in observation")
  }

  if (type == "start_end") {
    cdm[[name]] <- cdm[[name]] |>
      dplyr::mutate(
        cohort_end_date = dplyr::if_else(
          .data$cohort_start_date <= .data$cohort_end_date,
          .data$cohort_end_date,
          .data$cohort_start_date
        )
      ) |>
      dplyr::compute(
        temporary = FALSE, name = name,
        logPrefix = "CohortConstructor_fulfillCohortReqs_filterStartEnd_"
      )
  }

  return(cdm[[name]])
}

conceptSetToCohortSet <- function(conceptSet, cdm) {
  cohSet <- dplyr::tibble("cohort_name" = names(conceptSet)) |>
    dplyr::mutate(
      "cohort_definition_id" = as.integer(dplyr::row_number()),
      "cdm_version" = attr(cdm, "cdm_version"),
      "vocabulary_version" = CodelistGenerator::vocabularyVersion(cdm)
    )
  if (length(conceptSet) == 0) {
    cohSet <- cohSet |>
      dplyr::mutate("cohort_name" = character())
  }
  return(cohSet)
}

conceptSetToCohortCodelist <- function(conceptSet) {
  cohortSet <- dplyr::tibble("cohort_name" = names(conceptSet)) |>
    dplyr::mutate("cohort_definition_id" = as.integer(dplyr::row_number()))

  lapply(conceptSet, dplyr::as_tibble) |>
    dplyr::bind_rows(.id = "cohort_name") |>
    dplyr::inner_join(cohortSet, by = "cohort_name") |>
    dplyr::mutate("type" = "index event", "value" = as.integer(.data$value)) |>
    dplyr::select("cohort_definition_id",
                  "codelist_name" = "cohort_name",
                  "concept_id" = "value",
                  "type"
    )
}

# upload codes to cdm and add domain
uploadCohortCodelistToCdm <- function(cdm, cohortCodelist, tableCohortCodelist, tableName) {
  if (is.null(tableName)) {
    cdm <- omopgenerics::insertTable(
      cdm = cdm,
      name = tableCohortCodelist,
      table = cohortCodelist |>
        dplyr::select("cohort_definition_id", "concept_id")
    )

    cdm[[tableCohortCodelist]] <- cdm[[tableCohortCodelist]] |>
      dplyr::left_join(cdm[["concept"]] |>
                         dplyr::select("concept_id", "domain_id"), by = "concept_id") |>
      dplyr::mutate(
        "concept_id" = as.integer(.data$concept_id),
        "domain_id" = tolower(.data$domain_id)
      ) |>
      dplyr::compute(
        name = tableCohortCodelist,
        temporary = FALSE,
        overwrite = TRUE,
        logPrefix = "CohortConstructor_uploadCohortCodelist"
      )
  } else {
    domains <- domainsData |>
      dplyr::filter(.data$table %in% .env$tableName) |>
      dplyr::select("domain_id")
    cohortCodelist <- cohortCodelist |>
      dplyr::select("cohort_definition_id", "concept_id") |>
      dplyr::cross_join(domains) |>
      dplyr::mutate(
        "concept_id" = as.integer(.data$concept_id),
        "domain_id" = tolower(.data$domain_id)
      )

    cdm <- omopgenerics::insertTable(
      cdm = cdm,
      name = tableCohortCodelist,
      table = cohortCodelist
    )
  }

  cdm
}

reportConceptsFromUnsopportedDomains <- function(cdm,
                                                 tableCohortCodelist,
                                                 supportedDomains) {
  ud <- cdm[[tableCohortCodelist]] |>
    dplyr::group_by(.data$domain_id) |>
    dplyr::tally() |>
    dplyr::collect() |>
    dplyr::filter(!.data$domain_id %in% .env$supportedDomains)
  for (k in seq_len(nrow(ud))) {
    cli::cli_inform(
      c("x" = "Domain {.strong {ud$domain_id[k]}} ({ud$n[k]} concept{?s}) excluded because it is not supported.")
    )
  }
}

getDomainCohort <- function(cdm,
                            table,
                            concept,
                            start,
                            end,
                            extraCols,
                            tableCohortCodelist,
                            domain,
                            name,
                            typeConceptId,
                            subsetIndividuals,
                            tablePrefix,
                            source = FALSE) {

  if (source) {
    name = paste0(name, "_source")
  }

  if (!concept %in% colnames(cdm[[table]])) {
    cli::cli_abort("{concept} not found in {table} table")
  }
  if (!start %in% colnames(cdm[[table]])) {
    cli::cli_abort("{start} not found in {table} table")
  }
  if (!end %in% colnames(cdm[[table]])) {
    cli::cli_abort("{end} not found in {table} table")
  }

  if (!is.null(typeConceptId)) {
    col <- omopgenerics::omopColumns(table = table, field = "type_concept")
    cdm[[table]] <- cdm[[table]] |>
      dplyr::filter(.data[[col]] %in% .env$typeConceptId)
  }

  # codelist + cohort filtered to domain
  cdm[[paste0(tablePrefix, "temp_codelist_cohort_id")]] <- cdm[[tableCohortCodelist]] |>
    dplyr::filter(.data$domain_id %in% .env$domain) |>
    dplyr::select("cohort_definition_id", "concept_id") |>
    dplyr::distinct() |>
    dplyr::compute(temporary = FALSE,
                   name = paste0(tablePrefix, "temp_codelist_cohort_id"),
                   logPrefix = "CohortConstructor_tempCodelistCohortId_")
  # codelist only (will use for main join)
  cdm[[paste0(tablePrefix, "temp_codelist")]] <- cdm[[paste0(tablePrefix, "temp_codelist_cohort_id")]] |>
    dplyr::select("concept_id") |>
    dplyr::distinct() |>
    dplyr::compute(temporary = FALSE,
                   name = paste0(tablePrefix, "temp_codelist"),
                   logPrefix = "CohortConstructor_tempCodelist_")

  addIndex(
    cohort = cdm[[paste0(tablePrefix, "temp_codelist_cohort_id")]],
    cols = c("cohort_definition_id", "concept_id")
  )
  addIndex(
    cohort = cdm[[paste0(tablePrefix, "temp_codelist")]],
    cols = "concept_id",
    unique = TRUE
  )

  if (is.null(subsetIndividuals)) {
    tempCohort <- cdm[[table]] |>
      dplyr::select(
        "subject_id" = "person_id",
        "concept_id" = dplyr::all_of(.env$concept),
        "cohort_start_date" = dplyr::all_of(.env$start),
        "cohort_end_date" = dplyr::all_of(.env$end),
        dplyr::any_of(extraCols)
      ) |>
      dplyr::inner_join(
        cdm[[paste0(tablePrefix, "temp_codelist")]],
        by = "concept_id"
      ) |>
      dplyr::compute(temporary = FALSE, name = name,
                     logPrefix = "CohortConstructor_tempCohort_")

  } else {
    tempCohort <- cdm[[table]] |>
      dplyr::select(
        "subject_id" = "person_id",
        "concept_id" = dplyr::all_of(.env$concept),
        "cohort_start_date" = dplyr::all_of(.env$start),
        "cohort_end_date" = dplyr::all_of(.env$end),
        dplyr::any_of(extraCols)
      ) |>
      dplyr::inner_join(subsetIndividuals, by = "subject_id") |>
      dplyr::compute(temporary = FALSE, name = name,
                     logPrefix = "CohortConstructor_subsetIndividuals_")

    tempCohort <- tempCohort |>
      dplyr::inner_join(
        cdm[[paste0(tablePrefix, "temp_codelist")]],
        by = "concept_id"
      ) |>
      dplyr::compute(temporary = FALSE, name = name,
                     logPrefix = "CohortConstructor_tempCohort_")
  }
  tempCohort <- tempCohort |>
    dplyr::inner_join(
      cdm[[paste0(tablePrefix, "temp_codelist_cohort_id")]],
      by = "concept_id"
    ) |>
    dplyr::select("cohort_definition_id",
                  "subject_id",
                  "cohort_start_date",
                  "cohort_end_date",
                  dplyr::any_of(extraCols)) |>
    dplyr::compute(temporary = FALSE, name = name,
                   logPrefix = "CohortConstructor_tempCohort_")
}

extendOverlap <- function(cohort,
                          name) {

  cdm <- omopgenerics::cdmReference(cohort)

  # Because once we add to a record this may cause a new overlap
  # will do a while loop until all overlaps are resolved
  while (hasOverlap(cohort)) {
    cli::cli_inform("Recursively adding overlapping records")
    workingTblNames <- paste0(omopgenerics::uniqueTableName(), "_", c(1:4))
    cohort <- cohort |>
      dplyr::mutate(record_id = dplyr::row_number()) |>
      dplyr::compute(temporary = FALSE,
                     name = workingTblNames[1],
                     logPrefix = "CohortConstructor_extendOverlap_hasOverlap_")

    # keep overlapping records
    cohort_overlap <- cohort |>
      dplyr::inner_join(cohort,
                        by = c("cohort_definition_id", "subject_id"),
                        suffix = c("", "_overlap")) |>
      dplyr::filter(
        .data$record_id != .data$record_id_overlap,
        .data$cohort_start_date <= .data$cohort_end_date_overlap &
          .data$cohort_end_date >= .data$cohort_start_date_overlap
      ) |>
      dplyr::select("cohort_definition_id", "subject_id",
                    "cohort_start_date", "cohort_end_date",
                    "record_id") |>
      dplyr::distinct() |>
      dplyr::compute(temporary = FALSE,
                     name = workingTblNames[2],
                     logPrefix = "CohortConstructor_extendOverlap_keepOverlap_")

    cohort_no_overlap <- cohort |>
      dplyr::anti_join(cohort_overlap |>
                         dplyr::select("record_id"),
                       by = "record_id") |>
      dplyr::select(!"record_id") |>
      dplyr::compute(temporary = FALSE,
                     name = workingTblNames[3],
                     logPrefix = "CohortConstructor_extendOverlap_noOverlap_")

    cohort_overlap <- cohort_overlap |>
      dplyr::mutate(days = clock::date_count_between(
        start = .data$cohort_start_date,
        end = .data$cohort_end_date,
        precision = "day"
      )) |>
      dplyr::group_by(dplyr::pick("cohort_definition_id",
                                  "subject_id")) |>
      dplyr::summarise(cohort_start_date = min(.data$cohort_start_date, na.rm = TRUE),
                       days = as.integer(sum(.data$days, na.rm = TRUE))) |>
      dplyr::ungroup() |>
      dplyr::mutate(cohort_end_date = as.Date(clock::add_days(
        x = .data$cohort_start_date, n = .data$days
      ))) |>
      dplyr::select(!"days") |>
      dplyr::compute(temporary = FALSE,
                     name = workingTblNames[4],
                     logPrefix = "CohortConstructor_extendOverlap_update_")

    cohort <- dplyr::union_all(cohort_overlap, cohort_no_overlap) |>
      dplyr::compute(name = name, temporary = FALSE)
  }

  cohort
}

hasOverlap <- function(cohort) {
  overlaps <- cohort |>
    dplyr::group_by(.data$cohort_definition_id, .data$subject_id) |>
    dplyr::arrange(.data$cohort_start_date) |>
    dplyr::mutate(
      "next_cohort_start_date" = dplyr::lead(.data$cohort_start_date)
    ) |>
    dplyr::filter(.data$cohort_end_date >= .data$next_cohort_start_date) |>
    dplyr::ungroup() |>
    dplyr::tally() |>
    dplyr::collect()

  if (overlaps$n > 0) {
    cli::cli_inform(" - {overlaps$n} overlapping record{?s} found")
    return(TRUE)
  } else {
    return(FALSE)
  }
}

finaliseConceptCohort <- function(cdm,
                                  name,
                                  cohortSet,
                                  reasons = character(),
                                  cohortCodelist = NULL,
                                  empty = FALSE) {
  if (isTRUE(empty)) {
    cdm <- omopgenerics::emptyCohortTable(cdm = cdm, name = name)
    counts <- dplyr::tibble(
      cohort_definition_id = integer(),
      number_records = integer(),
      number_subjects = integer()
    )
  } else {
    counts <- cdm[[name]] |>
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
  }

  cohortAttritionRef <- dplyr::tibble(
    cohort_definition_id = cohortSet$cohort_definition_id,
    reason_id = 1L,
    reason = if (nrow(cohortSet) == 0) character() else reasons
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

  cdm[[name]] <- cdm[[name]] |>
    dplyr::select(
      "cohort_definition_id",
      "subject_id",
      "cohort_start_date",
      "cohort_end_date"
    ) |>
    omopgenerics::newCohortTable(
      cohortSetRef = cohortSet,
      cohortAttritionRef = cohortAttritionRef,
      cohortCodelistRef = cohortCodelist,
      .softValidation = TRUE
    )

  if (!isTRUE(empty)) {
    addIndex(
      cohort = cdm[[name]],
      cols = c("subject_id", "cohort_start_date")
    )
  }

  return(cdm[[name]])
}

internalEmptyCohort <- function(cdm, name, cohortSetRef = NULL, cohortAttritionRef = NULL) {
  cdm <- omopgenerics::emptyCohortTable(cdm = cdm, name = name)
  if (!is.null(cohortSetRef)) {
    cdm[[name]] <- cdm[[name]] |>
      omopgenerics::newCohortTable(
        cohortSetRef = cohortSetRef,
        cohortAttritionRef = dplyr::tibble(
          "cohort_definition_id" = cohortSetRef$cohort_definition_id,
          "number_records" = 0L,
          "number_subjects" = 0L,
          "reason_id" = 1L,
          "reason" = "Qualifying initial events",
          "excluded_records" = NA_integer_,
          "excluded_subjects" = NA_integer_
        )
      )
  }
  cdm[[name]]
}

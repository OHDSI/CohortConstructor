#' Create a new cohort table from stratifying an existing one
#'
#' @description
#' `stratifyCohorts()` creates new cohorts by splitting existing cohorts
#' according to specified columns in `cohort`. Settings, attrition, and
#' codelist attributes are updated for each resulting stratum, with
#' `target_cohort_id`, `target_cohort_name`, `target_cohort_table_name`, and
#' `strata_columns` added to settings (overwriting any conflicting columns
#' with an informational message). If `strata` is empty or the cohort has no
#' records, `subsetCohorts()` is returned instead; if `cohortId` is empty or
#' invalid, a warning is issued and an empty cohort table is returned.
#'
#' @inheritParams cohortDoc
#' @inheritParams cohortIdSubsetDoc
#' @inheritParams nameDoc
#' @param strata A list of character vectors (or a single character vector,
#' which is wrapped in a list) naming columns in `cohort` to stratify by.
#' Each element defines a separate stratification combination; if empty,
#' no stratification is applied.
#' @param removeStrata `TRUE` or `FALSE`. If `TRUE` strata
#'  columns will be removed from the final cohort table. If `FALSE` they
#'  will be kept.
#' @inheritParams softValidationDoc
#'
#' @return A `cohort_table` object in the CDM containing the stratified
#'   cohorts under `name`, with updated settings, attrition, and
#'   codelist attributes. If `cohortId` is empty or invalid, an empty
#'   `cohort_table` is returned with a warning.
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' library(PatientProfiles)
#' cdm <- mockCohortConstructor()
#'
#' cdm$my_cohort <- cdm$cohort1 |>
#'   addAge(ageGroup = list("child" = c(0, 17), "adult" = c(18, Inf))) |>
#'   addSex(name = "my_cohort") |>
#'   stratifyCohorts(
#'     strata = list("sex", c("sex", "age_group")), name = "my_cohort"
#'   )
#'
#' cdm$my_cohort
#'
#' settings(cdm$my_cohort)
#'
#' attrition(cdm$my_cohort)
#' }
stratifyCohorts <- function(cohort,
                            strata,
                            cohortId = NULL,
                            removeStrata = TRUE,
                            name = tableName(cohort),
                            .softValidation = FALSE) {
  # checks
  name <- validateNameArgumentInternal(missing(name), name, tableName(cohort))
  cohort <- omopgenerics::validateCohortArgument(cohort)
  cdm <- omopgenerics::validateCdmArgument(omopgenerics::cdmReference(cohort))
  cohortId <- omopgenerics::validateCohortIdArgument(
    {{ cohortId }}, cohort, validation = "warning"
  )
  strata <- omopgenerics::validateStrataArgument(strata, table = cohort)
  omopgenerics::assertLogical(removeStrata, length = 1)
  omopgenerics::assertLogical(.softValidation, length = 1)

  if (length(cohortId) == 0) {
    return(emptyStratifyCohort(cdm = cdm, name = name))
  }

  if (length(strata) == 0 ||
      sum(cohortCount(cohort)$number_records) == 0) {
    if (removeStrata) {
      cohort <- cohort |>
        dplyr::select(!dplyr::any_of(unique(unlist(strata))))
    }
    return(
      subsetCohorts(
        cohort = cohort,
        cohortId = cohortId,
        name = name
      )
    )
  }

  stratifyCohortsInternal(
    cohort = cohort,
    cdm = cdm,
    strata = strata,
    cohortId = cohortId,
    removeStrata = removeStrata,
    name = name,
    .softValidation = .softValidation
  )
}

#' Create a new cohort table stratified by sex (Female and Male)
#'
#' @description
#' `stratifyBySex()` stratifies the input cohorts by sex. Both
#' `<target_cohort_name>_female` and `<target_cohort_name>_male` cohorts are
#' returned.
#'
#' @inheritParams cohortDoc
#' @inheritParams cohortIdSubsetDoc
#' @inheritParams nameDoc
#' @inheritParams softValidationDoc
#'
#' @return A `cohort_table` object in the CDM containing sex stratified cohorts.
#'
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#'
#' cdm$cohort1_sex <- stratifyBySex(cdm$cohort1, name = "cohort1_sex")
#'
#' cdm$cohort1_sex
#' settings(cdm$cohort1_sex)
#' attrition(cdm$cohort1_sex)
#' }
stratifyBySex <- function(cohort,
                          cohortId = NULL,
                          name = tableName(cohort),
                          .softValidation = FALSE) {
  # checks
  name <- validateNameArgumentInternal(missing(name), name, tableName(cohort))
  cohort <- omopgenerics::validateCohortArgument(cohort)
  cdm <- omopgenerics::validateCdmArgument(omopgenerics::cdmReference(cohort))
  cohortId <- omopgenerics::validateCohortIdArgument(
    {{ cohortId }}, cohort, validation = "warning"
  )
  omopgenerics::assertLogical(.softValidation, length = 1)

  if (length(cohortId) == 0) {
    return(emptyStratifyCohort(cdm = cdm, name = name))
  }

  origTableName <- tableName(cohort)
  origSettings <- settings(cohort)
  origAttrition <- attrition(cohort)
  origCodelist <- attr(cohort, "cohort_codelist")
  tmpSexCol <- omopgenerics::uniqueId(exclude = colnames(cohort), prefix = "sex_")
  tmpName <- omopgenerics::uniqueTableName()

  on.exit(omopgenerics::dropSourceTable(cdm = cdm, name = tmpName), add = TRUE)

  cohortSex <- cohort
  if (isTRUE(needsIdFilter(cohort = cohort, cohortId = cohortId))) {
    cohortSex <- cohortSex |>
      dplyr::filter(.data$cohort_definition_id %in% .env$cohortId)
  }

  cohortSex <- cohortSex |>
    PatientProfiles::addSex(sexName = tmpSexCol, name = NULL) |>
    dplyr::filter(.data[[tmpSexCol]] %in% c("Female", "Male")) |>
    dplyr::compute(
      name = tmpName,
      temporary = FALSE,
      logPrefix = "CohortConstructor_stratifyBySex_filter_"
    )

  relabelSexAttrition <- function(att) {
    att |>
      dplyr::group_by(.data$cohort_definition_id) |>
      dplyr::mutate(
        "reason" = dplyr::if_else(
          .data$reason_id == max(.data$reason_id),
          dplyr::case_when(
            .data$reason == "filter strata: sex == Female" ~ "Not female",
            .data$reason == "filter strata: sex == Male" ~ "Not male",
            .default = .data$reason
          ),
          .data$reason
        )
      ) |>
      dplyr::ungroup()
  }

  stratifyCohortsInternal(
    cohort = cohortSex,
    cdm = cdm,
    strata = list(tmpSexCol),
    cohortId = cohortId,
    removeStrata = TRUE,
    name = name,
    strataNames = stats::setNames("sex", tmpSexCol),
    expectedLevels = list("sex" = c("Female", "Male")),
    origTableName = origTableName,
    origSettings = origSettings,
    origAttrition = origAttrition,
    origCodelist = origCodelist,
    relabelAttrition = relabelSexAttrition,
    .softValidation = .softValidation
  )
}

#' Create a new cohort table stratified by age group
#'
#' @description
#' `stratifyByAgeGroup()` stratifies the input cohorts by age group. Records
#' with ages outside the specified bands are excluded. Cohort names follow
#' `<target_cohort_name>_<age_group>` in lowercase with
#' spaces replaced by underscores (e.g. `<target_cohort_name>_0_to_17`).
#'
#' @inheritParams cohortDoc
#' @inheritParams cohortIdSubsetDoc
#' @inheritParams nameDoc
#' @param ageGroup A single list of age groups (unnamed or named in snake_case),
#'   e.g. `list(c(0, 17), c(18, 64), c(65, Inf))` or
#'   `list("child" = c(0, 17), "young_adult" = c(18, 64))`.
#' @param atFirst `TRUE` or `FALSE`. If `FALSE`, age group is
#'   evaluated at each entry's `cohort_start_date`. If `TRUE`, age group is
#'   evaluated at each subject's first `cohort_start_date` within each cohort,
#'   keeping any subsequent entries associated with that initial age group.
#' @inheritParams softValidationDoc
#'
#' @return A `cohort_table` object in the CDM containing age-group stratified
#'   cohorts.
#'
#' @export
stratifyByAgeGroup <- function(cohort,
                               ageGroup,
                               cohortId = NULL,
                               atFirst = FALSE,
                               name = tableName(cohort),
                               .softValidation = FALSE) {
  # checks
  name <- validateNameArgumentInternal(missing(name), name, tableName(cohort))
  cohort <- omopgenerics::validateCohortArgument(cohort)
  cdm <- omopgenerics::validateCdmArgument(omopgenerics::cdmReference(cohort))
  cohortId <- omopgenerics::validateCohortIdArgument(
    {{ cohortId }}, cohort, validation = "warning"
  )
  if (is.list(ageGroup) && length(ageGroup) > 0) {
    bandList <- if (length(ageGroup) == 1 && is.list(ageGroup[[1]])) {
      ageGroup[[1]]
    } else {
      ageGroup
    }
    userNames <- names(bandList)
    userNames <- userNames[!is.na(userNames) & nzchar(userNames)]
    badNames <- userNames[userNames != omopgenerics::toSnakeCase(userNames)]
    if (length(badNames) > 0) {
      cli::cli_abort(
        c(
          "x" = "User-supplied names in `ageGroup` must be in snake_case.",
          "i" = "Invalid name{?s}: {.val {badNames}}."
        )
      )
    }
  }
  ageGroup <- omopgenerics::validateAgeGroupArgument(
    ageGroup = ageGroup,
    multipleAgeGroup = FALSE,
    overlap = FALSE,
    null = FALSE
  )
  omopgenerics::assertLogical(atFirst, length = 1)
  omopgenerics::assertLogical(.softValidation, length = 1)
  ageGroupLabels <- names(ageGroup[[1]])

  if (length(cohortId) == 0) {
    return(emptyStratifyCohort(cdm = cdm, name = name))
  }

  origTableName <- tableName(cohort)
  origSettings <- settings(cohort)
  origAttrition <- attrition(cohort)
  origCodelist <- attr(cohort, "cohort_codelist")
  origCols <- colnames(cohort)
  tmpAgeGroupCol <- omopgenerics::uniqueId(exclude = origCols, prefix = "age_group_")
  tmpAgeCol <- omopgenerics::uniqueId(
    exclude = c(origCols, tmpAgeGroupCol), prefix = "age_"
  )
  tmpIndexCol <- omopgenerics::uniqueId(
    exclude = c(origCols, tmpAgeGroupCol, tmpAgeCol), prefix = "first_entry_"
  )
  tmpName <- omopgenerics::uniqueTableName()

  on.exit(omopgenerics::dropSourceTable(cdm = cdm, name = tmpName), add = TRUE)

  cohortAge <- cohort
  if (isTRUE(needsIdFilter(cohort = cohort, cohortId = cohortId))) {
    cohortAge <- cohortAge |>
      dplyr::filter(.data$cohort_definition_id %in% .env$cohortId)
  }

  if (atFirst) {
    cohortAge <- cohortAge |>
      dplyr::group_by(.data$cohort_definition_id, .data$subject_id) |>
      dplyr::mutate(
        !!tmpIndexCol := min(.data$cohort_start_date, na.rm = TRUE)
      ) |>
      dplyr::ungroup()
    indexDateCol <- tmpIndexCol
  } else {
    indexDateCol <- "cohort_start_date"
  }

  names(ageGroup) <- tmpAgeGroupCol
  cohortAge <- cohortAge |>
    PatientProfiles::addAge(
      indexDate = indexDateCol,
      ageName = tmpAgeCol,
      ageGroup = ageGroup,
      name = NULL
    ) |>
    dplyr::select(!dplyr::any_of(c(tmpAgeCol, tmpIndexCol))) |>
    dplyr::filter(.data[[tmpAgeGroupCol]] %in% .env$ageGroupLabels) |>
    dplyr::compute(
      name = tmpName,
      temporary = FALSE,
      logPrefix = "CohortConstructor_stratifyByAgeGroup_filter_"
    )

  relabelAgeGroupAttrition <- function(att) {
    att |>
      dplyr::group_by(.data$cohort_definition_id) |>
      dplyr::mutate(
        "reason" = dplyr::if_else(
          .data$reason_id == max(.data$reason_id) &
            startsWith(.data$reason, "filter strata: age_group == "),
          paste0(
            "Not in age group ",
            sub("^filter strata: age_group == ", "", .data$reason)
          ),
          .data$reason
        )
      ) |>
      dplyr::ungroup()
  }

  stratifyCohortsInternal(
    cohort = cohortAge,
    cdm = cdm,
    strata = list(tmpAgeGroupCol),
    cohortId = cohortId,
    removeStrata = TRUE,
    name = name,
    strataNames = stats::setNames("age_group", tmpAgeGroupCol),
    expectedLevels = list("age_group" = ageGroupLabels),
    origTableName = origTableName,
    origSettings = origSettings,
    origAttrition = origAttrition,
    origCodelist = origCodelist,
    formatCohortName = function(x) tolower(gsub("\\s+", "_", trimws(x))),
    relabelAttrition = relabelAgeGroupAttrition,
    .softValidation = .softValidation
  )
}

# Internal helpers ----

emptyStratifyCohort <- function(cdm, name) {
  cli::cli_warn("Returning empty cohort as `cohortId` is not valid.")
  cdm <- omopgenerics::emptyCohortTable(cdm = cdm, name = name)
  cdm[[name]]
}

prepareTargetSettings <- function(origSettings, cohortId, strataCols, tableName) {
  set <- origSettings |>
    dplyr::filter(.data$cohort_definition_id %in% .env$cohortId)
  dropCols <- colnames(set)[colnames(set) %in% c(
    strataCols,
    "target_cohort_id",
    "target_cohort_name",
    "target_cohort_table_name",
    "strata_columns"
  )]
  if (length(dropCols) > 0) {
    cli::cli_inform(c("!" = "{dropCols} will be overwritten in settings."))
    set <- set |> dplyr::select(!dplyr::all_of(dropCols))
  }
  set |>
    dplyr::mutate("target_cohort_table_name" = .env$tableName) |>
    dplyr::rename(
      "target_cohort_id" = "cohort_definition_id",
      "target_cohort_name" = "cohort_name"
    )
}

remapCohortCodelist <- function(idMap, codelist) {
  idMap |>
    dplyr::select("cohort_definition_id", "target_cohort_id") |>
    dplyr::inner_join(
      codelist |>
        dplyr::rename("target_cohort_id" = "cohort_definition_id"),
      by = "target_cohort_id",
      relationship = "many-to-many"
    ) |>
    dplyr::select(!"target_cohort_id")
}

stratifyCohortsInternal <- function(cohort,
                                    cdm,
                                    strata,
                                    cohortId,
                                    removeStrata,
                                    name,
                                    strataNames = NULL,
                                    expectedLevels = NULL,
                                    origTableName = tableName(cohort),
                                    origSettings = settings(cohort),
                                    origAttrition = attrition(cohort),
                                    origCodelist = attr(cohort, "cohort_codelist"),
                                    formatCohortName = tolower,
                                    relabelAttrition = NULL,
                                    .softValidation = FALSE) {
  dbStrataCols <- unique(unlist(strata))
  colMap <- stats::setNames(dbStrataCols, dbStrataCols)
  if (!is.null(strataNames)) {
    matched <- intersect(names(strataNames), dbStrataCols)
    colMap[matched] <- unname(strataNames[matched])
  }
  outStrata <- lapply(strata, function(x) unname(colMap[x]))
  outStrataCols <- unique(unlist(outStrata))

  set <- prepareTargetSettings(
    origSettings = origSettings,
    cohortId = cohortId,
    strataCols = outStrataCols,
    tableName = origTableName
  )

  # get counts for attrition
  counts <- cohort |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(
      "cohort_definition_id", dbStrataCols
    )))) |>
    dplyr::summarise(
      "number_subjects" = dplyr::n_distinct(.data$subject_id),
      "number_records" = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::collect() |>
    dplyr::rename(dplyr::all_of(stats::setNames(names(colMap), unname(colMap)))) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(c(
      "cohort_definition_id", outStrataCols
    ))))

  newSettings <- getNewSettingsStrata(
    set = set,
    strata = outStrata,
    counts = counts,
    expectedLevels = expectedLevels,
    formatCohortName = formatCohortName
  )

  nm <- omopgenerics::uniqueTableName()
  on.exit(omopgenerics::dropSourceTable(cdm = cdm, name = nm), add = TRUE)
  cdm <- omopgenerics::insertTable(
    cdm = cdm,
    name = nm,
    table = newSettings |>
      dplyr::select(dplyr::all_of(c(
        "cohort_definition_id",
        "target_cohort_id",
        "strata_columns",
        outStrataCols
      ))) |>
      dplyr::rename(dplyr::all_of(colMap))
  )

  newCohort <- vector("list", length(strata))
  for (k in seq_along(strata)) {
    dbColsK <- strata[[k]]
    outColsK <- outStrata[[k]]
    newCohort[[k]] <- cohort |>
      dplyr::rename("target_cohort_id" = "cohort_definition_id") |>
      dplyr::inner_join(
        cdm[[nm]] |>
          dplyr::filter(.data$strata_columns == !!paste0(outColsK, collapse = "; ")) |>
          dplyr::select(
            "cohort_definition_id",
            "target_cohort_id",
            dplyr::all_of(dbColsK)
          ),
        by = c("target_cohort_id", dbColsK)
      )
  }

  newAttrition <- getNewAttritionStrata(origAttrition, newSettings, counts)
  if (!is.null(relabelAttrition)) {
    newAttrition <- relabelAttrition(newAttrition)
  }

  idMap <- if (inherits(origCodelist, "tbl_lazy")) cdm[[nm]] else newSettings
  newCodelist <- remapCohortCodelist(idMap = idMap, codelist = origCodelist)

  newCohort <- purrr::reduce(newCohort, dplyr::union_all) |>
    dplyr::select(!dplyr::any_of(c("target_cohort_id", "id", dbStrataCols[removeStrata]))) |>
    dplyr::relocate(dplyr::all_of(omopgenerics::cohortColumns("cohort"))) |>
    dplyr::compute(
      name = name,
      temporary = FALSE,
      logPrefix = "CohortConstructor_stratifyCohorts_reduce_"
    ) |>
    omopgenerics::newCohortTable(
      cohortSetRef = newSettings,
      cohortAttritionRef = newAttrition,
      cohortCodelistRef = newCodelist,
      .softValidation = .softValidation
    )

  addIndex(
    cohort = newCohort,
    cols = c("subject_id", "cohort_start_date")
  )

  return(newCohort)
}

getNewSettingsStrata <- function(set,
                                 strata,
                                 counts,
                                 expectedLevels = NULL,
                                 formatCohortName = tolower) {
  lapply(strata, function(x) {
    values <- lapply(stats::setNames(x, x), function(col) {
      obs <- unique(counts[[col]])
      if (!is.null(expectedLevels) && col %in% names(expectedLevels)) {
        union(expectedLevels[[col]], obs)
      } else {
        obs
      }
    })
    set |>
      dplyr::cross_join(
        tidyr::expand_grid(!!!values) |>
          tidyr::unite(
            col = "cohort_name",
            dplyr::all_of(x),
            sep = "_",
            remove = FALSE
          ) |>
          dplyr::mutate("strata_columns" = paste0(x, collapse = "; ")) |>
          dplyr::relocate("strata_columns")
      )
  }) |>
    dplyr::bind_rows() |>
    dplyr::mutate(
      "cohort_name" = paste0(
        .data$target_cohort_name, "_", formatCohortName(.data$cohort_name)
      ),
      "cohort_definition_id" = dplyr::row_number()
    )
}

getNewAttritionStrata <- function(originalAttrition, set, counts) {
  numCohorts <- nrow(set)
  newAttrition <- rep(list(originalAttrition), numCohorts)
  for (k in seq_len(numCohorts)) {
    tcdi <- set$target_cohort_id[k]
    ccdi <- set$cohort_definition_id[k]
    strata <- set$strata_columns[k] |>
      strsplit(split = "; ") |>
      unlist()
    newAttrition[[k]] <- newAttrition[[k]] |>
      dplyr::filter(.data$cohort_definition_id == .env$tcdi) |>
      dplyr::mutate("cohort_definition_id" = .env$ccdi)
    count <- counts |>
      dplyr::filter(.data$cohort_definition_id == .env$tcdi)
    for (i in seq_along(strata)) {
      strat <- strata[i]
      val <- set[[strat]][k]
      reason <- paste0("filter strata: ", strat, " == ", val)
      count <- count |>
        dplyr::filter(.data[[strat]] == .env$val)
      newAttrition[[k]] <- newAttrition[[k]] |>
        addAttritionLine(reason, count)
    }
  }
  newAttrition |> dplyr::bind_rows()
}

addAttritionLine <- function(oldAttrition, reason, count) {
  nr <- as.integer(sum(count$number_records))
  ns <- as.integer(sum(count$number_subjects))
  oldAttrition |>
    dplyr::union_all(
      oldAttrition |>
        dplyr::filter(.data$reason_id == max(.data$reason_id)) |>
        dplyr::mutate(
          "reason" = .env$reason,
          "excluded_records" = .data$number_records - .env$nr,
          "excluded_subjects" = .data$number_subjects - .env$ns,
          "number_records" = .env$nr,
          "number_subjects" = .env$ns,
          "reason_id" = .data$reason_id + 1L
        )
    )
}

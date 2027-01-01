# Argument descriptions repeated > 1:

#' Helper for consistent documentation of `cohort`.
#'
#' @param cohort A cohort table in a cdm reference.
#'
#' @name cohortDoc
#' @keywords internal
NULL


#' Helper for consistent documentation of `cohortId`.
#'
#' @param cohortId Vector identifying which cohorts to include
#'   (`cohort_definition_id` or `cohort_name`). If `NULL`, all
#'   cohorts are included. Cohorts not included are removed from
#'   the cohort set, unless retained via arguments such as
#'   `keepOriginalCohorts = TRUE`, or excluded when `negate =
#'   TRUE`.
#'
#' @name cohortIdSubsetDoc
#' @keywords internal
NULL


#' Helper for consistent documentation of `cohortId`.
#'
#' @param cohortId Vector identifying which cohorts to modify
#' (cohort_definition_id or cohort_name). If NULL, all cohorts will be
#' used; otherwise, only the specified cohorts will be modified, and the
#' rest will remain unchanged.
#'
#' @name cohortIdModifyDoc
#' @keywords internal
NULL


#' Helper for consistent documentation of `name`.
#'
#' @param name Name of the new cohort table created in the cdm object.
#'
#' @name nameDoc
#' @keywords internal
NULL


#' Helper for consistent documentation of `conceptSet`.
#'
#' @param conceptSet A `conceptSet`, which can either be a `codelist` or a
#'   `conceptSetExpression` (validated with
#'   `omopgenerics::validateConceptSetArgument()`). Only one
#'   entry is allowed in `measurementCohort()`. If empty,
#'   `conceptCohort()` and `measurementCohort()` return an
#'   empty cohort, and `requireConceptIntersect()` returns the
#'   input cohort.
#'
#' @name conceptSetDoc
#' @keywords internal
NULL


#' Helper for consistent documentation of `cdm`.
#'
#' @param cdm A cdm reference.
#'
#' @name cdmDoc
#' @keywords internal
NULL


#' Helper for consistent documentation of `gap`.
#'
#' @param gap Number of days between two subsequent cohort entries to be
#'   merged in a single cohort record. Must be a single non-negative
#'   integerish numeric value (defaults to `0`). In `collapseCohorts`
#'   and `unionCohorts`, `Inf` merges all entries within the same
#'   observation period.
#'
#' @name gapDoc
#' @keywords internal
NULL


#' Helper for consistent documentation of `dateColumns` and `returnReason`.
#'
#' @param dateColumns Character vector indicating date columns in the cohort
#' table to consider.
#' @param returnReason If TRUE it will return a column indicating which of the
#' `dateColumns` was used.
#' @param multipleReasons If TRUE multiple reasons can be returned (reasons will
#' appear in the order of `dateColumns` separated by `; `), if FALSE only the
#' first reason based on the order of `dateColumns` will be returned.
#' @param keepDateColumns If TRUE the returned cohort will keep columns in
#' `dateColumns`.
#'
#' @name columnDateDoc
#' @keywords internal
NULL


#' Helper for consistent documentation of `window`.
#'
#' @param window A numeric vector of length two (or a list containing a single
#'   length-two numeric vector) specifying the minimum and maximum
#'   days from `indexDate` over which to consider events. Only one
#'   time window is supported.
#'
#' @name windowDoc
#' @keywords internal
NULL


#' Helper for consistent documentation of arguments in `requireIntersect`
#' functions.
#'
#' @param indexDate Name of the column in the cohort that contains the date to
#' compute the intersection.
#' @param intersections A range indicating number of intersections for
#' criteria to be fulfilled. If a single number is passed, the number of
#' intersections must match this.
#' @param targetStartDate Start date of reference in the target table.
#' @param targetEndDate End date of reference in the target table. If `NULL`,
#'   incidence of target event in the window will be
#'   considered as intersection, otherwise prevalence of
#'   that event will be used as intersection (overlap
#'   between cohort and event).
#' @param censorDate Whether to censor overlap events at a specific date or a
#' column date of the cohort.
#' @param targetCohortTable Name of the cohort table that we want to check for
#'   intersect.
#' @param targetCohortId Vector of cohort definition IDs to include. If
#'   `NULL`, all cohorts in `targetCohortTable` are
#'   included.
#' @param tableName Name of the table to check for intersect.
#' @param inObservation If TRUE only records inside an observation period will
#' be considered
#' @param cohortCombinationCriteria Can be 'all', 'any', or a numeric vector
#'   (length 1 or 2) that specifies how many of
#'   the target cohorts must meet the
#'   intersection requirement. Examples: 'all':
#'   must meet criteria for each of the target
#'   cohorts. 'any': must meet criteria for at
#'   least one of the target cohorts. Single
#'   value: e.g., `4`, exactly 4 cohorts must
#'   meet the criteria. If there were 4 target
#'   cohorts, this would be the same as 'all'.
#'   Range: e.g., `c(2, Inf)`, must meet
#'   criteria for at least 2 of the target
#'   cohorts. Note, `c(1, Inf)` is equivalent
#'   to 'any'.
#'
#'
#' @name requireIntersectDoc
#' @keywords internal
NULL

#' Helper for consistent documentation of arguments in `atFirst`
#' functions.
#' @param atFirst A logical value of length 1. If `FALSE` (the default), the
#'   requirement is applied to all records; if `TRUE`, it is only
#'   required for the first entry of each subject.
#' @name atFirstDoc
#' @keywords internal
NULL

#' Helper for consistent documentation of arguments in `requireDemographics`.
#'
#' @param ageRange A list of vectors specifying minimum and maximum age.
#' @param sex Can be "Both", "Male" or "Female".
#' @param minPriorObservation A minimum number of continuous prior observation
#' days in the database.
#' @param minFutureObservation A minimum number of continuous future observation
#' days in the database.
#' @param indexDate Variable in cohort that contains the date to compute the
#' demographics characteristics on which to restrict on.
#' @param requirementInteractions If TRUE, cohorts will be created for
#' all combinations of ageGroup, sex, and daysPriorObservation. If FALSE, only
#' the first value specified for the other factors will be used. Consequently,
#' order of values matters when requirementInteractions is FALSE.
#'
#' @name requireDemographicsDoc
#' @keywords internal
NULL

#' Helper for consistent documentation of `keepOriginalCohorts`.
#'
#' @param keepOriginalCohorts A logical of length 1. If `TRUE`, the original
#'   cohorts will be returned together with the new
#'   ones. If `FALSE`, only the new cohort(s) will be
#'   returned.
#'
#' @name keepOriginalCohortsDoc
#' @keywords internal
NULL

#' Helper for consistent documentation of `collapse`.
#'
#' @param collapse Whether to collapse the overlapping records (`TRUE`,
#'   default) or drop the records that have an ongoing prior
#'   record (`FALSE`).
#'
#' @name collapseDoc
#' @keywords internal
NULL

#' Helper for consistent documentation of `days`.
#'
#' @param days Integer with the number of days to add or name of a column (that
#' must be numeric) to add.
#'
#' @name daysDoc
#' @keywords internal
NULL

#' Helper for consistent documentation of `requireFullContribution`.
#'
#' @param requireFullContribution Whether to require individuals to contribute all
#' required days. If TRUE, those individuals for which adding days would take
#' them out of observation will be dropped. If FALSE, days will only be added
#' up to the day when the individual leaves observation.
#'
#' @name requireFullContributionDoc
#' @keywords internal
NULL

#' Helper for consistent documentation of `.softValidation`.
#'
#' @param .softValidation Whether to perform a soft validation of consistency.
#' If set to FALSE four additional checks will be performed: 1) a check that
#' cohort end date is not before cohort start date,  2) a check that there
#' are no missing values in required columns, 3) a check that cohort duration is
#' all within observation period, and 4) that there are no overlapping
#' cohort entries
#'
#' @name softValidationDoc
#' @keywords internal
NULL

#' Helper for consistent documentation of `conceptCohort`, `measurementCohort`,
#' and `customCohort`.
#'
#' @param typeConceptId Integerish numeric vector of type concept IDs used to
#'   subset tables. See:
#'   https://athena.ohdsi.org/search-terms/terms?conceptClass=Type+Concept.
#'   If `NULL` (default) no filtering is applied; if an
#'   empty non-`NULL` vector is provided, an empty cohort
#'   is returned.
#' @param useRecordsBeforeObservation If FALSE, only records that fall entirely
#' (start and end) within an observation period are used.
#' If TRUE, records that start before an observation period are included by
#' shifting their start date to the beginning of the individual's subsequent
#' observation period, and records that start or end outside an observation
#' period are trimmed so that cohort records fall entirely within the
#' corresponding observation period.
#' @param useSourceFields If TRUE, the source concept_id fields will also be
#' used when identifying relevant clinical records. If FALSE, only the standard
#' concept_id fields will be used.
#' @param subsetCohort A single character string referring to a cohort table
#'   or a cdm table (containing a `person_id` or `subject_id` column) in `cdm`
#'   containing individuals for whom cohorts will be generated. Only individuals
#'   in this table will appear in the generated cohort. If `NULL` (default), no
#'   subsetting is applied.
#' @param subsetCohortId Optional. Specifies cohort IDs from the `subsetCohort`
#'   table to include. If none are provided, all cohorts from the `subsetCohort`
#'   are included. Ignored with a warning when `subsetCohort` is a cdm table
#'   rather than a cohort table.
#'
#' @name baseCohortDoc
#' @keywords internal
NULL

#' Helper for consistent documentation of `reason`.
#'
#' @param reason A single character string to populate the reason in the
#'   attrition.
#'
#' @name simpleReasonDoc
#' @keywords internal
NULL

reasonParams <- function(nm) {
  list(
    concept = list(
      opt = c("concept_set"),
      len = NULL,
      description = paste0(
        "Character vector of length 1 or with one reason per concept set, or ",
        "a glue expression producing those reasons."
      )
    ),
    measurement = list(
      opt = c("cohort_name", "concept_set"),
      len = NULL,
      description = paste0(
        "Character vector of length 1 or with one reason per cohort, or ",
        "a glue expression producing those reasons."
      )
    ),
    custom = list(
      opt = c("cohort_name", "tableName", "field"),
      len = NULL,
      description = paste0(
        "Character vector of length 1 or with one reason per cohort, or ",
        "a glue expression producing those reasons."
      )
    ),
    in_date_range = list(
      opt = c("indexDate", "temporality", "date", "atFirst"),
      len = NULL,
      description = paste0(
        "Character vector with one reason per supplied date bound, in ",
        "lower-then-upper order, or a glue expression producing that many reasons. ",
        "Unbounded dates do not require a reason."
      )
    ),
    duration = list(
      opt = c("daysInCohort"),
      len = 1
    ),
    age = list(
      opt = c("ageRange", "atFirst"),
      len = 1
    ),
    sex = list(
      opt = c("sex", "atFirst"),
      len = 1
    ),
    prior_observation = list(
      opt = c("minPriorObservation", "atFirst"),
      len = 1
    ),
    future_observation = list(
      opt = c("minFutureObservation", "atFirst"),
      len = 1
    ),
    min_cohort_count = list(
      opt = c("minCohortCount"),
      len = 1
    ),
    collapse = list(
      opt = c("gap"),
      len = 1
    ),
    observation_period = list(
      opt = c("startDate", "endDate", "minPriorObservation"),
      len = 1
    )
  )[[nm]]
}

reasonDoc <- function(nm) {
  params <- reasonParams(nm)
  if (is.null(params$len)) {
    return(paste0(
      params$description, " Glue expressions can contain: ",
      paste0("`{", params$opt, "}`", collapse = ", "), "."
    ))
  }
  paste0(
    "Character string of length ", params$len, " or glue expression that is ",
    "used to append one line in the attrition table. ",
    "Glue statement can contain: ",
    paste0("`{", params$opt, "}`", collapse = ", "), ". After gluing it must ",
    "produce a length ", params$len, " character."
  )
}

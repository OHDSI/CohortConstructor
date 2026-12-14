#' Add an index to a cohort table
#'
#' @description
#' Adds an index on `subject_id` and `cohort_start_date` to a cohort table.
#' Currently, indexes are only created when the table is stored in a
#' PostgreSQL or SQL Server database.
#'
#' @inheritParams cohortDoc
#'
#' @return The cohort table
#' @export
#'
#' @examples
#' \donttest{
#' library(CohortConstructor)
#' cdm <- mockCohortConstructor()
#' cdm$cohort1 <- addCohortTableIndex(cdm$cohort1)
#' }
addCohortTableIndex <- function(cohort) {
  cohort <- omopgenerics::validateCohortArgument(cohort)

  addIndex(
    cohort = cohort,
    cols = c("subject_id", "cohort_start_date"),
    unique = FALSE
  )

  return(cohort)
}

addIndex <- function(cohort, cols, unique = FALSE) {
  omopgenerics::assertCharacter(cols, minNumCharacter = 1)
  omopgenerics::assertLogical(unique, length = 1)

  missingCols <- setdiff(cols, colnames(cohort))
  if (length(missingCols) > 0) {
    cli::cli_abort("Columns not found in cohort table: {.val {missingCols}}")
  }

  cdm <- omopgenerics::cdmReference(cohort)
  name <- omopgenerics::tableName(cohort)
  dbType <- omopgenerics::sourceType(cohort)

  if (is.null(dbType) || !dbType %in% c("postgresql", "sql server")) {
    return(invisible(NULL))
  }

  con <- attr(cdm, "dbcon")
  writeSchema <- attr(cdm, "write_schema")

  if ("prefix" %in% names(writeSchema)) {
    prefix <- unname(writeSchema["prefix"])
    schemaParts <- unname(writeSchema[names(writeSchema) != "prefix"])
  } else {
    prefix <- NULL
    schemaParts <- unname(writeSchema)
  }

  tableName <- paste0(prefix, name)
  uniqueSql <- if (isTRUE(unique)) "UNIQUE " else ""
  quotedCols <- paste0(DBI::dbQuoteIdentifier(con, cols), collapse = ", ")
  rawIndexName <- paste0("ix_", gsub("^#", "", tableName), "_", paste0(cols, collapse = "_"))

  if (dbType == "postgresql") {
    indexName <- substr(rawIndexName, 1, 63)
    schema <- if (length(schemaParts) > 0) schemaParts[1] else "public"
    fullTable <- DBI::dbQuoteIdentifier(con, DBI::Id(schema = schema, table = tableName))

    existingIndex <- DBI::dbGetQuery(
      con,
      paste0(
        "SELECT indexname FROM pg_indexes WHERE ",
        "schemaname = ", DBI::dbQuoteString(con, schema),
        " AND tablename = ", DBI::dbQuoteString(con, tableName),
        " AND indexname = ", DBI::dbQuoteString(con, indexName), ";"
      )
    )

    if (nrow(existingIndex) > 0) {
      cli::cli_inform("Index already exists - skipping")
      return(invisible(NULL))
    }

    cli::cli_inform("Adding index to table")
    quotedIdx <- DBI::dbQuoteIdentifier(con, indexName)
    query <- paste0(
      "CREATE ", uniqueSql, "INDEX ", quotedIdx,
      " ON ", fullTable, " (", quotedCols, ");"
    )
    suppressMessages(DBI::dbExecute(con, query))

    cli::cli_inform("Updating table statistics")
    suppressMessages(DBI::dbExecute(con, paste0("ANALYZE ", fullTable, ";")))

  } else if (dbType == "sql server") {
    indexName <- substr(rawIndexName, 1, 128)
    isTemp <- startsWith(tableName, "#")

    if (isTemp) {
      fullTable <- DBI::dbQuoteIdentifier(con, tableName)
      objLookup <- paste0("OBJECT_ID(", DBI::dbQuoteString(con, paste0("tempdb..", tableName)), ")")
      sysIndexes <- "tempdb.sys.indexes"
    } else {
      fullTable <- DBI::dbQuoteIdentifier(con, DBI::Id(schema = schemaParts, table = tableName))
      rawFullName <- paste0(c(schemaParts, tableName), collapse = ".")
      dbPrefix <- if (length(schemaParts) > 1) {
        paste0(DBI::dbQuoteIdentifier(con, schemaParts[1]), ".")
      } else {
        ""
      }
      objLookup <- paste0("OBJECT_ID(", DBI::dbQuoteString(con, rawFullName), ")")
      sysIndexes <- paste0(dbPrefix, "sys.indexes")
    }

    checkQuery <- paste0(
      "SELECT i.name AS index_name FROM ", sysIndexes, " i ",
      "WHERE i.object_id = ", objLookup,
      " AND i.name = ", DBI::dbQuoteString(con, indexName), ";"
    )

    existingIndex <- DBI::dbGetQuery(con, checkQuery)
    if (nrow(existingIndex) > 0) {
      cli::cli_inform("Index already exists - skipping")
      return(invisible(NULL))
    }

    cli::cli_inform("Adding index to table")
    quotedIdx <- DBI::dbQuoteIdentifier(con, indexName)
    query <- paste0(
      "CREATE ", uniqueSql, "INDEX ", quotedIdx,
      " ON ", fullTable, " (", quotedCols, ");"
    )
    suppressMessages(DBI::dbExecute(con, query))

    cli::cli_inform("Updating table statistics")
    suppressMessages(DBI::dbExecute(con, paste0("UPDATE STATISTICS ", fullTable, ";")))
  }

  return(invisible(NULL))
}

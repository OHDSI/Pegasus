# Copyright 2026 Observational Health Data Sciences and Informatics
#
# This file is part of Pegasus
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

#' Create the data model on the server
#'
#' @template PegasusConnectionDetails
#'
#' @returns
#' Does not return anything. Creates the tables of the data model on the server.
#'
#' @export
createDataModel <- function(pegasusConnection = NULL,
                            pegasusConnectionDetails = NULL,
                            pegasusDatabaseSchema) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertClass(pegasusConnection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(pegasusConnectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(pegasusDatabaseSchema, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(pegasusConnection) && is.null(pegasusConnectionDetails)) {
    stop("Must provide either pegasusConnection or pegasusConnectionDetails")
  }
  if (is.null(pegasusConnection)) {
    pegasusConnection <- DatabaseConnector::connect(pegasusConnectionDetails)
    on.exit(DatabaseConnector::disconnect(pegasusConnection))
  }

  message("Creating data model in schema ", pegasusDatabaseSchema)
  sql <- SqlRender::loadRenderTranslateSql(
    "CreateDataModel.sql",
    packageName = "Pegasus",
    dbms = DatabaseConnector::dbms(pegasusConnection),
    database_schema = pegasusDatabaseSchema
  )
  DatabaseConnector::executeSql(pegasusConnection, sql)
}

#' Get the current user name
#'
#' @returns
#' A string containing the name of the user in this R session.
#'
#' @export
getUser <- function() {
  user <- Sys.getenv("USERNAME")  # Windows
  if (user == "") {
    user <- Sys.getenv("USER")    # macOS / Linux
  }
  return(user)
}

#' Upload phenotypes and their clinical definitions
#'
#' @param phenotypes A tibble with at least two columns: `phenotypeName`, and `clinicalDefinition`. Other allowed
#'                   columns are `creator`, `timeCreated`, `draft`, and `valid`.
#' @param creator The name of the user who created the clinical definitions. Not used when already specified in
#'                `phenotypes`.
#' @param timeCreated The time the clinical definitions were created. Not used when already specified in `phenotypes`.
#' @param draft Whether the clinical definition should be considered a draft (1) or not (0). Not used when already
#'              specified in `phenotypes`.
#' @param valid Whether the entries are still considered valid (1). Not used when already specified in `phenotypes`.
#' @template PegasusConnectionDetails
#'
#' @returns
#' Returns nothing. Is executed for uploading the data to the server.
#'
#' @export
uploadPhenotypes <- function(phenotypes,
                             creator = getUser(),
                             timeCreated = Sys.time(),
                             draft = 0,
                             valid = 1,
                             pegasusConnection = NULL,
                             pegasusConnectionDetails = NULL,
                             pegasusDatabaseSchema) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertDataFrame(phenotypes, min.rows = 1, add = errorMessages)
  checkmate::assertNames(colnames(phenotypes), must.include = c(
    "phenotypeName",
    "clinicalDefinition"
  ), add = errorMessages)
  checkmate::assertCharacter(creator, len = 1, add = errorMessages)
  checkmate::assertPOSIXct(timeCreated, len = 1, add = errorMessages)
  checkmate::assertInt(draft, lower = 0, upper = 1, add = errorMessages)
  checkmate::assertInt(valid, lower = 0, upper = 1, add = errorMessages)
  checkmate::assertClass(pegasusConnection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(pegasusConnectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(pegasusDatabaseSchema, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(pegasusConnection) && is.null(pegasusConnectionDetails)) {
    stop("Must provide either pegasusConnection or pegasusConnectionDetails")
  }
  if (is.null(pegasusConnection)) {
    pegasusConnection <- DatabaseConnector::connect(pegasusConnectionDetails)
    on.exit(DatabaseConnector::disconnect(pegasusConnection))
  }

  sql <- "
    SELECT phenotype_id,
      phenotype_name
    FROM @database_schema.phenotype;
  "
  existingPhenotypes <- DatabaseConnector::renderTranslateQuerySql(
    connection = pegasusConnection,
    sql = sql,
    database_schema = pegasusDatabaseSchema,
    snakeCaseToCamelCase = TRUE
  )
  if (nrow(existingPhenotypes) == 0) {
    lastId <- 0
  } else {
    lastId <- max(existingPhenotypes$phenotypeId)
  }

  overlap <- existingPhenotypes |>
    filter(.data$phenotypeName %in% phenotypes$phenotypeName)
  if (nrow(overlap) > 0) {
    stop(sprintf("Overlapping phenotype names found: '%s'", paste(overlap$phenotypeName, collapse = "', '")))
  }

  if ("phenotypeId" %in% names(phenotypes)) {
    overlap <- existingPhenotypes |>
      filter(.data$phenotypeId %in% phenotypes$phenotypeId)
    if (nrow(overlap) > 0) {
      stop(sprintf("Overlapping phenotype IDs found: %s", paste(overlap$phenotypeId, collapse = ", ")))
    }
  } else {
    phenotypes <- phenotypes |>
      mutate(phenotypeId = row_number() + lastId)
  }
  if (!"creator" %in% names(phenotypes)) {
    phenotypes <- phenotypes |>
      mutate(creator = !!creator)
  }
  if (!"timeCreated" %in% names(phenotypes)) {
    phenotypes <- phenotypes |>
      mutate(timeCreated = !!timeCreated)
  }
  if (!"draft" %in% names(phenotypes)) {
    phenotypes <- phenotypes |>
      mutate(draft = !!draft)
  }
  if (!"valid" %in% names(phenotypes)) {
    phenotypes <- phenotypes |>
      mutate(valid = !!valid)
  }
  DatabaseConnector::insertTable(
    connection = pegasusConnection,
    databaseSchema = pegasusDatabaseSchema,
    tableName = "phenotype",
    data = phenotypes,
    dropTableIfExists = FALSE,
    createTable = FALSE,
    tempTable = FALSE,
    camelCaseToSnakeCase = TRUE
  )
  message(sprintf("Uploaded %d record(s)", nrow(phenotypes)))
  invisible(NULL)
}

addPhenotypeIdIfMissing <- function(data, pegasusConnection, pegasusDatabaseSchema) {
  if (!"phenotypeId" %in% colnames(data)) {
    sql <- "
      SELECT phenotype_id,
        phenotype_name
      FROM @database_schema.phenotype;
    "
    existingPhenotypes <- DatabaseConnector::renderTranslateQuerySql(
      connection = pegasusConnection,
      sql = sql,
      database_schema = pegasusDatabaseSchema,
      snakeCaseToCamelCase = TRUE
    )
    missingPhenotypes <- data |>
      distinct(.data$phenotypeName) |>
      filter(!.data$phenotypeName %in% existingPhenotypes$phenotypeName)
    if (nrow(missingPhenotypes) > 0) {
      stop(sprintf("These phenotypes do not yet exist in the phenotype table: '%s'. Please upload them first.",
                   paste(missingPhenotypes$phenotypeName, collapse = "', '")))
    }
    data <- data |>
      inner_join(existingPhenotypes, by = join_by("phenotypeName"))
  }
  return(data)
}

#' Upload phenotype metadata
#'
#' @param phenotypeMetaData A data frame as created by the `generatePhenotypeMetaData()` function.
#' @template PegasusConnectionDetails
#'
#' @returns
#' Returns nothing. Is executed for uploading the data to the server.
#'
#' @export
uploadPhenotypeMetaData <- function(phenotypeMetaData,
                                    pegasusConnection = NULL,
                                    pegasusConnectionDetails = NULL,
                                    pegasusDatabaseSchema) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertDataFrame(phenotypeMetaData, min.rows = 1, add = errorMessages)
  checkmate::assertNames(colnames(phenotypeMetaData), must.include = c(
    "conditionName",
    # "clinicalRationale",
    "isPharmacovigilanceOutcome",
    "clinicalCourse",
    "expectedCareSetting",
    "sexConstraint",
    "minAgeYears",
    "maxAgeYears",
    "minimumInterepisodeGapDays",
    "recommendedCohortExit",
    "recommendedExitDays",
    "hasDiscreteRecordedSymptoms",
    "requiresDiagnosticTestOrProcedure",
    "requiresActiveTreatmentWithin30d",
    "expectsConditionSpecificFollowupOrSequelae1yr",
    # "confidence",
    "phenotypeId"
  ), add = errorMessages)
  checkmate::assertClass(pegasusConnection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(pegasusConnectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(pegasusDatabaseSchema, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(pegasusConnection) && is.null(pegasusConnectionDetails)) {
    stop("Must provide either pegasusConnection or pegasusConnectionDetails")
  }
  if (is.null(pegasusConnection)) {
    pegasusConnection <- DatabaseConnector::connect(pegasusConnectionDetails)
    on.exit(DatabaseConnector::disconnect(pegasusConnection))
  }

  sql <- "
    SELECT phenotype_id
    FROM @database_schema.phenotype_meta_data;
  "
  existingData <- DatabaseConnector::renderTranslateQuerySql(
    connection = pegasusConnection,
    sql = sql,
    database_schema = pegasusDatabaseSchema,
    snakeCaseToCamelCase = TRUE
  )
  overlap <- phenotypeMetaData |>
    inner_join(existingData, by = join_by("phenotypeId"))
  if (nrow(overlap) > 0) {
    stop(sprintf("Found %d existing records overlapping with new data in the phenotype_meta_data table.",
                 nrow(overlap)))
  }
  dataToUpload <- phenotypeMetaData |>
    select(
      "phenotypeId",
      # "clinicalRationale",
      "isPharmacovigilanceOutcome",
      "clinicalCourse",
      "expectedCareSetting",
      "sexConstraint",
      "minAgeYears",
      "maxAgeYears",
      "minimumInterepisodeGapDays",
      "recommendedCohortExit",
      "recommendedExitDays",
      "hasDiscreteRecordedSymptoms",
      "requiresDiagnosticTestOrProcedure",
      "requiresActiveTreatmentWithin30d",
      "expectsConditionSpecificFollowupOrSequelae1yr",
      # "confidence"
    )
  DatabaseConnector::insertTable(
    connection = pegasusConnection,
    databaseSchema = pegasusDatabaseSchema,
    tableName = "phenotype_meta_data",
    data = dataToUpload,
    dropTableIfExists = FALSE,
    createTable = FALSE,
    tempTable = FALSE,
    camelCaseToSnakeCase = TRUE
  )
  message(sprintf("Uploaded %d records to the phenotype_meta_data table", nrow(dataToUpload)))
  invisible(NULL)
}

#' Upload draft concept set targets
#'
#' @param draftConceptSetTargets Concept set targets as generated by the `generateConceptSetTargets()` function.
#' @template PegasusConnectionDetails
#'
#' @returns
#' Returns nothing. Is executed for uploading the data to the server.
#'
#' @export
uploadDraftConceptSetTargets <- function(draftConceptSetTargets,
                                         pegasusConnection = NULL,
                                         pegasusConnectionDetails = NULL,
                                         pegasusDatabaseSchema) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertDataFrame(draftConceptSetTargets, min.rows = 1, add = errorMessages)
  checkmate::assertNames(colnames(draftConceptSetTargets), must.include = c(
    "phenotypeId",
    "pertains",
    "category",
    "term",
    "conceptId",
    "conceptName",
    "domainId",
    "conceptClassId",
    "vocabularyId",
    "match"
  ), add = errorMessages)
  checkmate::assertClass(pegasusConnection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(pegasusConnectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(pegasusDatabaseSchema, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(pegasusConnection) && is.null(pegasusConnectionDetails)) {
    stop("Must provide either pegasusConnection or pegasusConnectionDetails")
  }
  if (is.null(pegasusConnection)) {
    pegasusConnection <- DatabaseConnector::connect(pegasusConnectionDetails)
    on.exit(DatabaseConnector::disconnect(pegasusConnection))
  }

  sql <- "
    SELECT phenotype_id,
      pertains,
      category,
      term,
      concept_id,
      concept_name
    FROM @database_schema.draft_concept_set_target;
  "
  existingDraftConceptSetTargets <- DatabaseConnector::renderTranslateQuerySql(
    connection = pegasusConnection,
    sql = sql,
    database_schema = pegasusDatabaseSchema,
    snakeCaseToCamelCase = TRUE
  )
  overlap <- existingDraftConceptSetTargets |>
    inner_join(draftConceptSetTargets, by = join_by("phenotypeId", "pertains", "category", "conceptId", "conceptName"))
  if (nrow(overlap) > 0) {
    stop(sprintf("%s rows of data overlap with existing data in the draft_concept_set_target table. Aborting",
                 nrow(overlap)))
  }
  draftConceptSetTargets <- addPhenotypeIdIfMissing(draftConceptSetTargets,
                                                    pegasusConnection = pegasusConnection,
                                                    pegasusDatabaseSchema = pegasusDatabaseSchema)
  dataToUpload <- draftConceptSetTargets |>
    select("phenotypeId",
           "pertains",
           "category",
           "term",
           "conceptId",
           "conceptName",
           "domainId",
           "conceptClassId",
           "vocabularyId",
           matchType = "match") |>
    distinct()

  DatabaseConnector::insertTable(
    connection = pegasusConnection,
    databaseSchema = pegasusDatabaseSchema,
    tableName = "draft_concept_set_target",
    data = dataToUpload,
    dropTableIfExists = FALSE,
    createTable = FALSE,
    tempTable = FALSE,
    camelCaseToSnakeCase = TRUE
  )
  message(sprintf("Uploaded %d records", nrow(draftConceptSetTargets)))
  invisible(NULL)
}


#' Upload concept sets
#'
#' @param conceptSets A data frame as created by the `generateConceptSets()` function.
#' @param valid Whether the entries are still considered valid (1). Not used when already specified in `conceptSets`.
#' @template PegasusConnectionDetails
#'
#' @returns
#' Returns nothing. Is executed for uploading the data to the server.
#'
#' @export
uploadConceptSets <- function(conceptSets,
                              valid = 1,
                              pegasusConnection = NULL,
                              pegasusConnectionDetails = NULL,
                              pegasusDatabaseSchema) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertDataFrame(conceptSets, min.rows = 1, add = errorMessages)
  checkmate::assertNames(colnames(conceptSets), must.include = c(
    "phenotypeId",
    "pertains",
    "category",
    "conceptId",
    "conceptName",
    "conceptSetId",
    "conceptSetName",
    "clinicalDefinition",
    "sourceType",
    "circeConceptSetExpression",
    "caprConceptSetExpression"
  ), add = errorMessages)
  checkmate::assertInt(valid, lower = 0, upper = 1, add = errorMessages)
  checkmate::assertClass(pegasusConnection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(pegasusConnectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(pegasusDatabaseSchema, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(pegasusConnection) && is.null(pegasusConnectionDetails)) {
    stop("Must provide either pegasusConnection or pegasusConnectionDetails")
  }
  if (is.null(pegasusConnection)) {
    pegasusConnection <- DatabaseConnector::connect(pegasusConnectionDetails)
    on.exit(DatabaseConnector::disconnect(pegasusConnection))
  }

  newConceptSets <- conceptSets |>
    filter(is.na(.data$conceptSetId))
  message(sprintf("Skipping %d of %d concept sets that already have a concept set ID.",
                  nrow(conceptSets) - nrow(newConceptSets),
                  nrow(conceptSets)))

  sql <- "
    SELECT concept_set_name,
      concept_id,
      has_descendants,
      clinical_definition
    FROM @database_schema.concept_set;
  "
  existingConceptSets <- DatabaseConnector::renderTranslateQuerySql(
    connection = pegasusConnection,
    sql = sql,
    database_schema = pegasusDatabaseSchema,
    snakeCaseToCamelCase = TRUE
  )
  overlap <- existingConceptSets |>
    inner_join(newConceptSets, by = join_by("conceptSetName", "conceptId", "hasDescendants", "clinicalDefinition"))
  if (nrow(overlap) > 0) {
    stop(sprintf("%s rows of data overlap with existing data in the concept_set table. Aborting",
                 nrow(overlap)))
  }

  sql <- "
    SELECT MAX(concept_set_id) AS last_id
    FROM @database_schema.concept_set;
  "
  lastId <- DatabaseConnector::renderTranslateQuerySql(
    connection = pegasusConnection,
    sql = sql,
    database_schema = pegasusDatabaseSchema,
    snakeCaseToCamelCase = TRUE
  )[1, 1]
  if (is.na(lastId)) {
    lastId <- 0
  }
  newConceptSets <- newConceptSets |>
    mutate(conceptSetId = row_number() + lastId)
  if (!"valid" %in% names(newConceptSets)) {
    newConceptSets <- newConceptSets |>
      mutate(valid = !!valid)
  }
  dataToUpload <- newConceptSets |>
    select("conceptSetId",
           "conceptSetName",
           "circeConceptSetExpression",
           "caprConceptSetExpression",
           "hasDescendants",
           "clinicalDefinition",
           "conceptId",
           "valid",
           csSourceType = "sourceType") |>
    distinct()
  DatabaseConnector::insertTable(
    connection = pegasusConnection,
    databaseSchema = pegasusDatabaseSchema,
    tableName = "concept_set",
    data = dataToUpload,
    dropTableIfExists = FALSE,
    createTable = FALSE,
    tempTable = FALSE,
    camelCaseToSnakeCase = TRUE
  )
  message(sprintf("Uploaded %d records to the concept_set table", nrow(dataToUpload)))

  # Upload to phenotype_to_concept_set table
  conceptSets <- conceptSets |>
    filter(!is.na(.data$conceptSetId)) |>
    bind_rows(newConceptSets)

  sql <- "
    SELECT *
    FROM @database_schema.phenotype_to_concept_set;
  "
  existingData <- DatabaseConnector::renderTranslateQuerySql(
    connection = pegasusConnection,
    sql = sql,
    database_schema = pegasusDatabaseSchema,
    snakeCaseToCamelCase = TRUE
  )
  overlap <- conceptSets |>
    inner_join(existingData, by = join_by("phenotypeId", "pertains", "category", "conceptSetId"))
  if (nrow(overlap) > 0) {
    stop(sprintf("Found %d existing records overlapping with new data in the phenotype_to_concept_set table.",
                 nrow(overlap)))
  }
  dataToUpload <- conceptSets |>
    select("phenotypeId",
           "pertains",
           "category",
           "conceptSetId")
  DatabaseConnector::insertTable(
    connection = pegasusConnection,
    databaseSchema = pegasusDatabaseSchema,
    tableName = "phenotype_to_concept_set",
    data = dataToUpload,
    dropTableIfExists = FALSE,
    createTable = FALSE,
    tempTable = FALSE,
    camelCaseToSnakeCase = TRUE
  )
  message(sprintf("Uploaded %d records to the phenotype_to_concept_set table", nrow(dataToUpload)))

  # Upload to draft_target_to_concept_set table
  dataToUpload <- conceptSets |>
    filter(!is.na(.data$conceptId)) |>
    select("phenotypeId",
           "pertains",
           "category",
           "conceptId",
           "conceptSetId")
  sql <- "
    SELECT *
    FROM @database_schema.draft_target_to_concept_set;
  "
  existingData <- DatabaseConnector::renderTranslateQuerySql(
    connection = pegasusConnection,
    sql = sql,
    database_schema = pegasusDatabaseSchema,
    snakeCaseToCamelCase = TRUE
  )
  overlap <- dataToUpload |>
    inner_join(existingData, by = join_by("phenotypeId", "pertains", "category", "conceptId", "conceptSetId"))
  if (nrow(overlap) > 0) {
    stop(sprintf("Found %d existing records overlapping with new data in the draft_target_to_concept_set table.",
                 nrow(overlap)))
  }
  DatabaseConnector::insertTable(
    connection = pegasusConnection,
    databaseSchema = pegasusDatabaseSchema,
    tableName = "draft_target_to_concept_set",
    data = dataToUpload,
    dropTableIfExists = FALSE,
    createTable = FALSE,
    tempTable = FALSE,
    camelCaseToSnakeCase = TRUE
  )
  message(sprintf("Uploaded %d records to the draft_target_to_concept_set table", nrow(dataToUpload)))
  invisible(NULL)
}

#' Upload database metadata
#'
#' @param databaseMetaData Database metadata as generated by the `getDatabaseMetaData()` function.
#' @template PegasusConnectionDetails
#'
#' @returns
#' Returns nothing. Is executed for uploading the data to the server.
#'
#' @export
uploadDatabaseMetaData <- function(databaseMetaData,
                                   pegasusConnection = NULL,
                                   pegasusConnectionDetails = NULL,
                                   pegasusDatabaseSchema) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertDataFrame(databaseMetaData, min.rows = 1, add = errorMessages)
  checkmate::assertNames(colnames(databaseMetaData), must.include = c(
    "databaseId",
    "cdmSourceName",
    "cdmSourceAbbreviation",
    "cdmReleaseDate",
    "cdmReleaseIdentifier",
    "vocabularyVersion",
    "cdmDatabaseSchema",
    "resultDatabaseSchema"
  ), add = errorMessages)
  checkmate::assertClass(pegasusConnection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(pegasusConnectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(pegasusDatabaseSchema, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(pegasusConnection) && is.null(pegasusConnectionDetails)) {
    stop("Must provide either pegasusConnection or pegasusConnectionDetails")
  }
  if (is.null(pegasusConnection)) {
    pegasusConnection <- DatabaseConnector::connect(pegasusConnectionDetails)
    on.exit(DatabaseConnector::disconnect(pegasusConnection))
  }

  sql <- "
    SELECT database_id
    FROM @database_schema.database_meta_data;
  "
  existingIds <- DatabaseConnector::renderTranslateQuerySql(
    connection = pegasusConnection,
    sql = sql,
    database_schema = pegasusDatabaseSchema,
    snakeCaseToCamelCase = TRUE
  )
  overlap <- existingIds |>
    inner_join(databaseMetaData, by = join_by("databaseId"))
  if (nrow(overlap) > 0) {
    stop(sprintf("%s rows of data overlap with existing data in the database_meta_data table. Aborting",
                 nrow(overlap)))
  }
  dataToUpload <- databaseMetaData |>
    select("databaseId",
           "cdmSourceName",
           "cdmSourceAbbreviation",
           "cdmReleaseDate",
           "cdmReleaseIdentifier",
           "vocabularyVersion",
           "cdmDatabaseSchema",
           "resultDatabaseSchema")
  DatabaseConnector::insertTable(
    connection = pegasusConnection,
    databaseSchema = pegasusDatabaseSchema,
    tableName = "database_meta_data",
    data = dataToUpload,
    dropTableIfExists = FALSE,
    createTable = FALSE,
    tempTable = FALSE,
    camelCaseToSnakeCase = TRUE
  )
  message(sprintf("Uploaded %d records", nrow(dataToUpload)))
  invisible(NULL)
}

#' Upload draft concept set targets
#'
#' @param conceptSetPersonCounts Concept set person counts as generated by the `createConceptSetCounts()` function.
#' @template PegasusConnectionDetails
#'
#' @returns
#' Returns nothing. Is executed for uploading the data to the server.
#'
#' @export
uploadConceptSetPersonCounts <- function(conceptSetPersonCounts,
                                         pegasusConnection = NULL,
                                         pegasusConnectionDetails = NULL,
                                         pegasusDatabaseSchema) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertDataFrame(conceptSetPersonCounts, min.rows = 1, add = errorMessages)
  checkmate::assertNames(colnames(conceptSetPersonCounts), must.include = c(
    "databaseId",
    "conceptSetId",
    "overallPersons",
    "conditionPersons",
    "drugPersons",
    "observationPersons",
    "measurementPersons",
    "procedurePersons",
    "devicePersons",
    "visitPersons"
  ), add = errorMessages)
  checkmate::assertClass(pegasusConnection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(pegasusConnectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(pegasusDatabaseSchema, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(pegasusConnection) && is.null(pegasusConnectionDetails)) {
    stop("Must provide either pegasusConnection or pegasusConnectionDetails")
  }
  if (is.null(pegasusConnection)) {
    pegasusConnection <- DatabaseConnector::connect(pegasusConnectionDetails)
    on.exit(DatabaseConnector::disconnect(pegasusConnection))
  }

  sql <- "
    SELECT concept_set_id,
      database_id
    FROM @database_schema.concept_set_person_count;
  "
  existingCounts <- DatabaseConnector::renderTranslateQuerySql(
    connection = pegasusConnection,
    sql = sql,
    database_schema = pegasusDatabaseSchema,
    snakeCaseToCamelCase = TRUE
  )
  overlap <- existingCounts |>
    inner_join(conceptSetPersonCounts, by = join_by("conceptSetId", "databaseId"))
  if (nrow(overlap) > 0) {
    stop(sprintf("%s rows of data overlap with existing data in the concept_set_person_count table. Aborting",
                 nrow(overlap)))
  }
  dataToUpload <- conceptSetPersonCounts |>
    select("databaseId",
           "conceptSetId",
           "overallPersons",
           "conditionPersons",
           "drugPersons",
           "observationPersons",
           "measurementPersons",
           "procedurePersons",
           "devicePersons",
           "visitPersons")
  DatabaseConnector::insertTable(
    connection = pegasusConnection,
    databaseSchema = pegasusDatabaseSchema,
    tableName = "concept_set_person_count",
    data = dataToUpload,
    dropTableIfExists = FALSE,
    createTable = FALSE,
    tempTable = FALSE,
    camelCaseToSnakeCase = TRUE
  )
  message(sprintf("Uploaded %d records", nrow(dataToUpload)))
  invisible(NULL)
}

#' Upload cohort definitions
#'
#' @param cohortDefinitions A tibble containing cohort definitions as generated by
#'                          `generateCohortDefinitionsUsingMonoFlowAgent()` or
#'                          `generateCohortDefinitionssUsingTemplates()`. Optionally, the ATLAS ID as generated by
#'                          `uploadCohortDefinitionsToAtlas()` can also be included.
#' @param valid Whether the entries are still considered valid (1). Not used when already specified in `phenotypes`.
#' @template PegasusConnectionDetails
#'
#' @returns
#' Returns nothing. Is executed for uploading the data to the server.
#'
#' @export
uploadCohortDefinitions <- function(cohortDefinitions,
                                    valid = 1,
                                    pegasusConnection = NULL,
                                    pegasusConnectionDetails = NULL,
                                    pegasusDatabaseSchema) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertDataFrame(cohortDefinitions, min.rows = 1, add = errorMessages)
  checkmate::assertNames(colnames(cohortDefinitions), must.include = c(
    "phenotypeId",
    "cohortDefinitionName",
    "circeCohortExpression",
    "caprCohortExpression",
    "cdSourceType"
  ), add = errorMessages)
  checkmate::assertInt(valid, lower = 0, upper = 1, add = errorMessages)
  checkmate::assertClass(pegasusConnection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(pegasusConnectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(pegasusDatabaseSchema, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(pegasusConnection) && is.null(pegasusConnectionDetails)) {
    stop("Must provide either pegasusConnection or pegasusConnectionDetails")
  }
  if (is.null(pegasusConnection)) {
    pegasusConnection <- DatabaseConnector::connect(pegasusConnectionDetails)
    on.exit(DatabaseConnector::disconnect(pegasusConnection))
  }

  sql <- "
    SELECT cohort_definition_id,
      cohort_definition_name
    FROM @database_schema.cohort_definition;
  "
  existingCohortDefinitions <- DatabaseConnector::renderTranslateQuerySql(
    connection = pegasusConnection,
    sql = sql,
    database_schema = pegasusDatabaseSchema,
    snakeCaseToCamelCase = TRUE
  )
  overlap <- existingCohortDefinitions |>
    filter(.data$cohortDefinitionName %in% cohortDefinitions$cohortDefinitionName)
  if (nrow(overlap) > 0) {
    stop(sprintf("Overlapping cohort definition names found: '%s'", paste(overlap$cohortDefinitionName, collapse = "', '")))
  }
  if (nrow(existingCohortDefinitions) == 0) {
    lastId <- 0
  } else {
    lastId <- max(existingCohortDefinitions$cohortDefinitionId)
  }
  dataToUpload <- cohortDefinitions |>
    mutate(cohortDefinitionId = lastId + row_number())

  if (!"valid" %in% names(dataToUpload)) {
    dataToUpload <- dataToUpload |>
      mutate(valid = !!valid)
  }
  if (!"atlasCohortDefinitionId" %in% names(dataToUpload)) {
    dataToUpload <- dataToUpload |>
      mutate(atlasCohortDefinitionId = NA_real_)
  }
  dataToUpload <- dataToUpload |>
    select(
      "phenotypeId",
      "cohortDefinitionId",
      "cohortDefinitionName",
      "circeCohortExpression",
      "caprCohortExpression",
      "cdSourceType",
      "valid",
      "atlasCohortDefinitionId"
    )

  DatabaseConnector::insertTable(
    connection = pegasusConnection,
    databaseSchema = pegasusDatabaseSchema,
    tableName = "cohort_definition",
    data = dataToUpload,
    dropTableIfExists = FALSE,
    createTable = FALSE,
    tempTable = FALSE,
    camelCaseToSnakeCase = TRUE
  )
  message(sprintf("Uploaded %d record(s)", nrow(dataToUpload)))
  invisible(NULL)
}

#' Upload cohort definition evaluations
#'
#' @param cohortDefinitionsEvaluations A tibble containing cohort definition evaluations as generated by
#'                                     `evaluateUsingKeeperReferenceCohorts()`.
#'                          `uploadCohortDefinitionsToAtlas()` can also be included.
#' @template PegasusConnectionDetails
#'
#' @returns
#' Returns nothing. Is executed for uploading the data to the server.
#'
#' @export
uploadCohortDefinitionEvaluations <- function(cohortDefinitionsEvaluations,
                                              pegasusConnection = NULL,
                                              pegasusConnectionDetails = NULL,
                                              pegasusDatabaseSchema) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertDataFrame(cohortDefinitionsEvaluations, min.rows = 1, add = errorMessages)
  checkmate::assertNames(colnames(cohortDefinitionsEvaluations), must.include = c(
    "cohortDefinitionId",
    "databaseId",
    "cohortEntries",
    "cohortSubjects",
    "generationSeconds",
    "truePositives",
    "falsePositives",
    "trueNegatives",
    "falseNegatives",
    "ppv",
    "ppvLb",
    "ppvUb",
    "sensitivity",
    "sensitivityLb",
    "sensitivityUb",
    "specificity",
    "specificityLb",
    "specificityUb",
    "npv",
    "npvLb",
    "npvUb",
    "evaluationType"
  ), add = errorMessages)
  checkmate::assertClass(pegasusConnection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(pegasusConnectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(pegasusDatabaseSchema, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(pegasusConnection) && is.null(pegasusConnectionDetails)) {
    stop("Must provide either pegasusConnection or pegasusConnectionDetails")
  }
  if (is.null(pegasusConnection)) {
    pegasusConnection <- DatabaseConnector::connect(pegasusConnectionDetails)
    on.exit(DatabaseConnector::disconnect(pegasusConnection))
  }

  sql <- "
    SELECT cohort_definition_id,
      database_id
    FROM @database_schema.cohort_definition_evaluation;
  "
  existingEvaluations <- DatabaseConnector::renderTranslateQuerySql(
    connection = pegasusConnection,
    sql = sql,
    database_schema = pegasusDatabaseSchema,
    snakeCaseToCamelCase = TRUE
  )

  overlap <- existingEvaluations |>
    inner_join(cohortDefinitionsEvaluations, by = join_by("cohortDefinitionId", "databaseId"))
  if (nrow(overlap) > 0) {
    stop("Overlapping cohort definition evaluations found")
  }

  dataToUpload <- cohortDefinitionsEvaluations |>
    select(
      "cohortDefinitionId",
      "databaseId",
      "cohortEntries",
      "cohortSubjects",
      "generationSeconds",
      "truePositives",
      "falsePositives",
      "trueNegatives",
      "falseNegatives",
      "ppv",
      "ppvLb",
      "ppvUb",
      "sensitivity",
      "sensitivityLb",
      "sensitivityUb",
      "specificity",
      "specificityLb",
      "specificityUb",
      "npv",
      "npvLb",
      "npvUb",
      "evaluationType"
    )

  DatabaseConnector::insertTable(
    connection = pegasusConnection,
    databaseSchema = pegasusDatabaseSchema,
    tableName = "cohort_definition_evaluation",
    data = dataToUpload,
    dropTableIfExists = FALSE,
    createTable = FALSE,
    tempTable = FALSE,
    camelCaseToSnakeCase = TRUE
  )
  message(sprintf("Uploaded %d record(s)", nrow(dataToUpload)))
  invisible(NULL)
}

#' Upload ATLAS instance
#'
#' @param baseUrl The base URL of the OHDSI Web API.
#' @template PegasusConnectionDetails
#'
#' @returns
#' Returns nothing. Is executed for uploading the data to the server.
#'
#' @export
uploadAtlasInstance <- function(baseUrl,
                                pegasusConnection = NULL,
                                pegasusConnectionDetails = NULL,
                                pegasusDatabaseSchema) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertCharacter(baseUrl, len = 1, add = errorMessages)
  checkmate::assertClass(pegasusConnection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(pegasusConnectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(pegasusDatabaseSchema, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(pegasusConnection) && is.null(pegasusConnectionDetails)) {
    stop("Must provide either pegasusConnection or pegasusConnectionDetails")
  }
  if (is.null(pegasusConnection)) {
    pegasusConnection <- DatabaseConnector::connect(pegasusConnectionDetails)
    on.exit(DatabaseConnector::disconnect(pegasusConnection))
  }

  sql <- "
    SELECT *
    FROM @database_schema.atlas_instance;
  "
  existingData <- DatabaseConnector::renderTranslateQuerySql(
    connection = pegasusConnection,
    sql = sql,
    database_schema = pegasusDatabaseSchema,
    snakeCaseToCamelCase = TRUE
  )
  if (nrow(existingData) != 0) {
    stop("An existing ATLAS instance is already registered with base URL ", existingData$baseUrl)
  }

  dataToUpload <- tibble(
    baseUrl = baseUrl
  )

  DatabaseConnector::insertTable(
    connection = pegasusConnection,
    databaseSchema = pegasusDatabaseSchema,
    tableName = "atlas_instance",
    data = dataToUpload,
    dropTableIfExists = FALSE,
    createTable = FALSE,
    tempTable = FALSE,
    camelCaseToSnakeCase = TRUE
  )
  message(sprintf("Uploaded %d record(s)", nrow(dataToUpload)))
  invisible(NULL)
}

#' Download phenotypes from the server
#'
#' @param phenotypeIds (Optional) A list of phenotype IDs for which to retrieve data.
#' @template PegasusConnectionDetails
#'
#' @returns
#' A tibble with one row per phenotype, including its ID, name, and clinical definition.
#'
#' @export
downloadPhenotypes <- function(phenotypeIds = NULL,
                               pegasusConnection = NULL,
                               pegasusConnectionDetails = NULL,
                               pegasusDatabaseSchema) {
  data <- genericDownload(
    tableName = "phenotype",
    phenotypeIds = phenotypeIds,
    pegasusConnection = pegasusConnection,
    pegasusConnectionDetails = pegasusConnectionDetails,
    pegasusDatabaseSchema = pegasusDatabaseSchema
  )
  return(data)
}

#' Download concept sets from the server
#'
#' @template PegasusConnectionDetails
#'
#' @returns
#' A tibble with one row per concept set, including its ID, name, and clinical definition.
#'
#' @export
downloadConceptSets <- function(pegasusConnection = NULL,
                                pegasusConnectionDetails = NULL,
                                pegasusDatabaseSchema) {
  data <- genericDownload(
    tableName = "concept_set",
    pegasusConnection = pegasusConnection,
    pegasusConnectionDetails = pegasusConnectionDetails,
    pegasusDatabaseSchema = pegasusDatabaseSchema
  )
  return(data)
}

#' Download database meta data from the server
#'
#' @template PegasusConnectionDetails
#'
#' @returns
#' A tibble with one row per database, including its ID and meta data.
#'
#' @export
downloadDatabaseMetaData <- function(pegasusConnection = NULL,
                                     pegasusConnectionDetails = NULL,
                                     pegasusDatabaseSchema) {
  data <- genericDownload(
    tableName = "database_meta_data",
    pegasusConnection = pegasusConnection,
    pegasusConnectionDetails = pegasusConnectionDetails,
    pegasusDatabaseSchema = pegasusDatabaseSchema
  )
  return(data)
}

genericDownload <- function(tableName,
                            phenotypeIds = NULL,
                            pegasusConnection,
                            pegasusConnectionDetails,
                            pegasusDatabaseSchema) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertIntegerish(phenotypeIds, null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(pegasusConnection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(pegasusConnectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(pegasusDatabaseSchema, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(pegasusConnection) && is.null(pegasusConnectionDetails)) {
    stop("Must provide either pegasusConnection or pegasusConnectionDetails")
  }
  if (is.null(pegasusConnection)) {
    pegasusConnection <- DatabaseConnector::connect(pegasusConnectionDetails)
    on.exit(DatabaseConnector::disconnect(pegasusConnection))
  }

  sql <- "
    SELECT *
    FROM @database_schema.@table
    {@has_phenotype_ids} ? {  WHERE phenotype_id IN (@phenotype_ids)}
    ;
  "
  data <- DatabaseConnector::renderTranslateQuerySql(
    connection = pegasusConnection,
    sql = sql,
    database_schema = pegasusDatabaseSchema,
    table = tableName,
    has_phenotype_ids = !is.null(phenotypeIds) && length(phenotypeIds) != 0,
    phenotype_ids = phenotypeIds,
    snakeCaseToCamelCase = TRUE
  )
  return(data)
}

#' Download concept sets for phenotypes from the server
#'
#' @param phenotypeIds (Optional) A list of phenotype IDs for which to retrieve data.
#' @template PegasusConnectionDetails
#'
#' @returns
#' A tibble with concept sets for each provided phenotype.
#'
#' @export
downloadPhenotypeToConceptSets <- function(phenotypeIds = NULL,
                                           pegasusConnection = NULL,
                                           pegasusConnectionDetails = NULL,
                                           pegasusDatabaseSchema) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertIntegerish(phenotypeIds, null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(pegasusConnection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(pegasusConnectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(pegasusDatabaseSchema, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)

  if (is.null(pegasusConnection) && is.null(pegasusConnectionDetails)) {
    stop("Must provide either pegasusConnection or pegasusConnectionDetails")
  }
  if (is.null(pegasusConnection)) {
    pegasusConnection <- DatabaseConnector::connect(pegasusConnectionDetails)
    on.exit(DatabaseConnector::disconnect(pegasusConnection))
  }

  sql <- "
    SELECT phenotype_id,
      pertains,
      category,
      concept_set.concept_set_id,
      concept_set_name,
      circe_concept_set_expression,
      capr_concept_set_expression,
      has_descendants,
      clinical_definition,
      concept_id ,
      valid,
      atlas_concept_set_id,
      cs_source_type
    FROM @database_schema.phenotype_to_concept_set
    INNER JOIN @database_schema.concept_set
      ON phenotype_to_concept_set.concept_set_id = concept_set.concept_set_id
    {@has_phenotype_ids} ? {WHERE phenotype_id IN (@phenotype_ids)};
  "
  result <-  DatabaseConnector::renderTranslateQuerySql(
    connection =  pegasusConnection,
    sql = sql,
    database_schema = pegasusDatabaseSchema,
    has_phenotype_ids = !is.null(phenotypeIds),
    phenotype_ids = phenotypeIds,
    snakeCaseToCamelCase = TRUE
  )
  return(result)
}

#' Download phenotype meta data from the server
#'
#' @param phenotypeIds (Optional) A list of phenotype IDs for which to retrieve data.
#' @template PegasusConnectionDetails
#'
#' @returns
#' A tibble with meta data for each provided phenotype.
#'
#' @export
downloadPhenotypeMetaData <- function(phenotypeIds = NULL,
                                      pegasusConnection = NULL,
                                      pegasusConnectionDetails = NULL,
                                      pegasusDatabaseSchema) {
  data <- genericDownload(
    tableName = "phenotype_meta_data",
    phenotypeIds = phenotypeIds,
    pegasusConnection = pegasusConnection,
    pegasusConnectionDetails = pegasusConnectionDetails,
    pegasusDatabaseSchema = pegasusDatabaseSchema
  )
  return(data)
}

#' Download phenotype meta data from the server
#'
#' @param phenotypeIds (Optional) A list of phenotype IDs for which to retrieve data.
#' @template PegasusConnectionDetails
#'
#' @returns
#' A tibble with meta data for each provided phenotype.
#'
#' @export
downloadCohortDefinition <- function(phenotypeIds = NULL,
                                     pegasusConnection = NULL,
                                     pegasusConnectionDetails = NULL,
                                     pegasusDatabaseSchema) {
  data <- genericDownload(
    tableName = "cohort_definition",
    phenotypeIds = phenotypeIds,
    pegasusConnection = pegasusConnection,
    pegasusConnectionDetails = pegasusConnectionDetails,
    pegasusDatabaseSchema = pegasusDatabaseSchema
  )
  return(data)
}

#' Update phenotype status
#'
#' @template Phenotypes
#' @param draft Whether the clinical definition should be considered a draft (1) or not (0). Not used when already
#'              specified in `phenotypes`.
#' @param valid Whether the entries are still considered valid (1). Not used when already specified in `phenotypes`.
#' @template PegasusConnectionDetails
#'
#' @returns
#' Returns nothing. Is executed for uploading the data to the server.
#'
#' @export
updatePhenotypeStatus <- function(phenotypes,
                                  draft = 0,
                                  valid = 1,
                                  pegasusConnection = NULL,
                                  pegasusConnectionDetails = NULL,
                                  pegasusDatabaseSchema) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertDataFrame(phenotypes, min.rows = 1, add = errorMessages)
  checkmate::assertNames(colnames(phenotypes), must.include = c(
    "phenotypeId"
  ), add = errorMessages)
  checkmate::assertInt(draft, lower = 0, upper = 1, add = errorMessages)
  checkmate::assertInt(valid, lower = 0, upper = 1, add = errorMessages)
  checkmate::assertClass(pegasusConnection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(pegasusConnectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(pegasusDatabaseSchema, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(pegasusConnection) && is.null(pegasusConnectionDetails)) {
    stop("Must provide either pegasusConnection or pegasusConnectionDetails")
  }
  if (is.null(pegasusConnection)) {
    pegasusConnection <- DatabaseConnector::connect(pegasusConnectionDetails)
    on.exit(DatabaseConnector::disconnect(pegasusConnection))
  }

  sql <- "
    SELECT phenotype_id,
      phenotype_name,
      draft,
      valid
    FROM @database_schema.phenotype;
  "
  currentStatus <- DatabaseConnector::renderTranslateQuerySql(
    connection = pegasusConnection,
    sql = sql,
    database_schema = pegasusDatabaseSchema,
    snakeCaseToCamelCase = TRUE
  )
  currentAndNewStatus <- phenotypes |>
    select("phenotypeId") |>
    left_join(currentStatus, by = join_by("phenotypeId"))
  missing <- currentAndNewStatus |>
    filter(is.na(.data$draft))
  if (nrow(missing) > 0) {
    stop(sprintf("Phenotypes not found in database: %s", paste(missing$phenotypeId, collapse = ", ")))
  }

  toUpdateDraft <- currentAndNewStatus |>
    filter(.data$draft != !!draft)

  if (nrow(toUpdateDraft) > 0) {
    sql <- sprintf("UPDATE @database_schema.phenotype SET draft = @draft WHERE phenotype_id = %d;",
                   toUpdateDraft$phenotypeId)
    sql <- paste(sql, collapse = "\n")
    DatabaseConnector::renderTranslateExecuteSql(
      connection = pegasusConnection,
      sql = sql,
      database_schema = pegasusDatabaseSchema,
      draft = draft
    )
    message(sprintf("Uploaded the draft field for %d record(s)", nrow(toUpdateDraft)))
  }
  toUpdateValid <- currentAndNewStatus |>
    filter(.data$valid != !!valid)

  if (nrow(toUpdateValid) > 0) {
    sql <- sprintf("UPDATE @database_schema.phenotype SET valid = @valid WHERE phenotype_id = %d;",
                   toUpdateValid$phenotypeId)
    sql <- paste(sql, collapse = "\n")
    DatabaseConnector::renderTranslateExecuteSql(
      connection = pegasusConnection,
      sql = sql,
      database_schema = pegasusDatabaseSchema,
      valid = valid
    )
    message(sprintf("Uploaded the valid field for %d record(s)", nrow(toUpdateValid)))
  }
  invisible(NULL)
}

#' Update phenotype name
#'
#' @param phenotypeId The ID of the phenotype
#' @param newPhenotypeName The new name of the phenotype
#' @template PegasusConnectionDetails
#'
#' @returns
#' Returns nothing. Is executed for uploading the data to the server.
#'
#' @export
updatePhenotypeName <- function(phenotypeId,
                                newPhenotypeName,
                                pegasusConnection = NULL,
                                pegasusConnectionDetails = NULL,
                                pegasusDatabaseSchema) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertInt(phenotypeId, add = errorMessages)
  checkmate::assertCharacter(newPhenotypeName, len = 1, add = errorMessages)
  checkmate::assertClass(pegasusConnection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(pegasusConnectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(pegasusDatabaseSchema, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(pegasusConnection) && is.null(pegasusConnectionDetails)) {
    stop("Must provide either pegasusConnection or pegasusConnectionDetails")
  }
  if (is.null(pegasusConnection)) {
    pegasusConnection <- DatabaseConnector::connect(pegasusConnectionDetails)
    on.exit(DatabaseConnector::disconnect(pegasusConnection))
  }

  sql <- "
    SELECT phenotype_id,
      phenotype_name
    FROM @database_schema.phenotype
    WHERE phenotype_id = @phenotype_id;
  "
  currentName <- DatabaseConnector::renderTranslateQuerySql(
    connection = pegasusConnection,
    sql = sql,
    database_schema = pegasusDatabaseSchema,
    phenotype_id = phenotypeId,
    snakeCaseToCamelCase = TRUE
  )

  if (nrow(currentName) == 0) {
    stop(sprintf("Phenotype ID not found in database: %d", phenotypeId))
  }

  message(sprintf("Renaming '%s' to '%s'", currentName$phenotypeName, newPhenotypeName))

  sql <- "
    UPDATE @database_schema.phenotype
    SET phenotype_name = @phenotype_name
    WHERE phenotype_id = @phenotype_id;
  "
  DatabaseConnector::renderTranslateExecuteSql(
    connection = pegasusConnection,
    sql = sql,
    database_schema = pegasusDatabaseSchema,
    phenotype_name = quoteSqlString(newPhenotypeName),
    phenotype_id = phenotypeId
  )
  invisible(NULL)
}

#' Delete phenotype(s)
#'
#' @template Phenotypes
#' @param cascade Delete all records in other tables referencing the phenotypes as well.
#' @template PegasusConnectionDetails
#'
#' @returns
#' Returns nothing. Is executed for deleting the data on the server.
#'
#' @export
deletePhenotype <- function(phenotypes,
                            cascade = TRUE,
                            pegasusConnection = NULL,
                            pegasusConnectionDetails = NULL,
                            pegasusDatabaseSchema) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertDataFrame(phenotypes, min.rows = 1, add = errorMessages)
  checkmate::assertNames(colnames(phenotypes), must.include = c(
    "phenotypeId"
  ), add = errorMessages)
  checkmate::assertIntegerish(phenotypes$phenotypeId, add = errorMessages)
  checkmate::assertLogical(cascade, len = 1, add = errorMessages)
  checkmate::assertClass(pegasusConnection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(pegasusConnectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(pegasusDatabaseSchema, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(pegasusConnection) && is.null(pegasusConnectionDetails)) {
    stop("Must provide either pegasusConnection or pegasusConnectionDetails")
  }
  if (is.null(pegasusConnection)) {
    pegasusConnection <- DatabaseConnector::connect(pegasusConnectionDetails)
    on.exit(DatabaseConnector::disconnect(pegasusConnection))
  }

  phenotypeIds <- unique(phenotypes$phenotypeId)

  if (cascade) {
    sql <- "
    DELETE FROM @database_schema.phenotype_meta_data
    WHERE phenotype_id IN (@phenotype_ids);

    DELETE FROM @database_schema.draft_concept_set_target
    WHERE phenotype_id IN (@phenotype_ids);

    DELETE FROM @database_schema.draft_target_to_concept_set
    WHERE phenotype_id IN (@phenotype_ids);

    DELETE FROM @database_schema.phenotype_to_concept_set
    WHERE phenotype_id IN (@phenotype_ids);

    DELETE FROM @database_schema.cohort_definition_evaluation
    WHERE cohort_definition_id IN (
      SELECT cohort_definition_id
      FROM @database_schema.cohort_definition
      WHERE phenotype_id IN (@phenotype_ids)
    );

    DELETE FROM @database_schema.cohort_definition_to_concept_set
    WHERE cohort_definition_id IN (
      SELECT cohort_definition_id
      FROM @database_schema.cohort_definition
      WHERE phenotype_id IN (@phenotype_ids)
    );

    DELETE FROM @database_schema.cohort_definition
    WHERE phenotype_id IN (@phenotype_ids);
  "
    DatabaseConnector::renderTranslateExecuteSql(
      connection = pegasusConnection,
      sql = sql,
      database_schema = pegasusDatabaseSchema,
      phenotype_ids = phenotypeIds
    )
  }

  sql <- "
    DELETE FROM @database_schema.phenotype
    WHERE phenotype_id IN (@phenotype_ids);
  "
  DatabaseConnector::renderTranslateExecuteSql(
    connection = pegasusConnection,
    sql = sql,
    database_schema = pegasusDatabaseSchema,
    phenotype_ids = phenotypeIds
  )
  message(sprintf("Deleted %d phenotype(s)", length(phenotypeIds)))

  invisible(NULL)
}

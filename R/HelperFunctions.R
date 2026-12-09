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

CONCEPT <- "Concept"
CONCEPT_PLUS_DESCENDANTS <- "Concept + descendants"
FROM_HUMAN_DEFINITION <- "From human definition"
FROM_AI_DEFINITION <- "From AI definition"


withCache <- function(expression, cacheFolder, fileName) {
  if (!is.null(cacheFolder)) {
    ext <- tolower(tools::file_ext(fileName))

    if (file.exists(file.path(cacheFolder, fileName))) {
      result <- switch(ext,
                       "rds" = readRDS(file.path(cacheFolder, fileName)),
                       "csv" = readr::read_csv(file.path(cacheFolder, fileName), show_col_types = FALSE),
                       "txt" = readLines(file.path(cacheFolder, fileName)),
                       "json" = readLines(file.path(cacheFolder, fileName)))
      return(result)
    }
  }
  result <- expression

  if (!is.null(cacheFolder)) {
    switch(ext,
           "rds" = saveRDS(result, file = file.path(cacheFolder, fileName)),
           "csv" = readr::write_csv(result, file.path(cacheFolder, fileName)),
           "txt" = writeLines(as.character(result), con = file.path(cacheFolder, fileName)),
           "json" = writeLines(as.character(result), con = file.path(cacheFolder, fileName)))
  }
  return(result)
}

queryLlm <- function(prompt,
                     systemPrompt = "",
                     llmClient,
                     costTracker = NULL,
                     outputType = NULL) {

  llmClient$set_system_prompt(systemPrompt)

  maxRetries <- 3
  attempt <- 0
  while (attempt <= maxRetries) {
    attempt <- attempt + 1
    llmClient$set_turns(list())
    tryCatch({
      if (is.null(outputType)) {
        response <- llmClient$chat(prompt, echo = "none")
      } else {
        llmClient$set_turns(list())
        if (getOption("forceUnstructured", FALSE)) {
          # Currently, LM Studio doesn't play nice with ellmer as it relates to structured output.
          response <- llmClient$chat(prompt, echo = "none")
          response <- gsub("^\\s*```json|```\\s*$", "", response)
          response <- jsonlite::fromJSON(response)
        } else {
          response <- llmClient$chat_structured(prompt, echo = "none", type = outputType)
        }
      }
      if (!is.null(costTracker)) {
        costTracker$amount <- costTracker$amount + llmClient$get_cost()
      }
      return(response)
    },
    error = function(e) {
      message("LLM attempt ", attempt, " failed: ", e$message)

      if (grepl("abort", e$message, ignore.case = TRUE)) {
        cat("Stopping the run as requested.\n")
        stop("Execution stopped by user.")
      }
      if (attempt >= maxRetries) {
        message("Reached attempt limit.")
        if (("body" %in% names(e) && grepl("content", e$body) && grepl("filter", e$body)) ||
            (grepl("content", e$message) && grepl("filter", e$message))) {
          error <- errorCondition(
            message = e$message,
            class = "ContentFilterError"
          )
          stop(error)
        } else {
          stop(e)
        }
      }
    })
  }
}

vectorSearch <- function(term, domains, conceptClasses = NULL, limit = 10, maxRetries = 3, waitTime = 2) {
  params <- list(
    q = term,
    domain_id = paste(domains, collapse = ","),
    limit = as.character(limit)
  )
  if (!is.null(conceptClasses)) {
    params$concept_class_id <- paste(conceptClasses, collapse = ",")
  }
  url <- "https://hecate.pantheon-hds.com/api/search_standard"

  queryString <- paste(
    names(params),
    vapply(params, utils::URLencode, character(1), reserved = TRUE),
    sep = "=",
    collapse = "&"
  )
  fullUrl <- paste0(url, "?", queryString)

  for (attempt in 1:maxRetries) {
    data <- tryCatch(
      {
        jsonlite::fromJSON(fullUrl)
      },
      error = function(e) {
        message(paste("Attempt", attempt, "failed with error:", e$message))
        return(NULL)
      }
    )

    if (!is.null(data)) {
      data <- dplyr::bind_rows(data$concepts) |>
        SqlRender::snakeCaseToCamelCaseNames()
      return(data)
    }
    if (attempt < maxRetries) {
      message(sprintf(
        "Search failed for '%s'. Retrying in %s seconds...",
        term,
        waitTime
      ))
      Sys.sleep(waitTime)
    }
  }
  stop(sprintf("All %s attempts failed for term '%s'.", maxRetries, term))
}

#' Create a cost tracking object
#'
#' @returns
#' Returns an object of type `CostTracker`.
#'
#' @export
createCostTracker <- function() {
  costTracker <- new.env()
  costTracker$amount <- 0
  class(costTracker) <- c("CostTracker", class(costTracker))
  return(costTracker)
}

# MD5 hash of an arbitrary R object, used for cache file names.
hashObject <- function(object) {
  file <- tempfile()
  on.exit(unlink(file))
  saveRDS(object, file, compress = FALSE, version = 2)
  # Skip the serialization header, which contains the R version
  bytes <- readBin(file, "raw", n = file.size(file))
  writeBin(bytes[-seq_len(14)], file)
  return(unname(tools::md5sum(file)))
}

# Jenkins one-at-a-time hash returning a signed 32-bit integer (identical to digest::digest2int).
hashStringToInt <- function(string, seed = 0L) {
  modulus <- 2^32
  xor32 <- function(a, b) {
    high <- bitwXor(as.integer(a %/% 65536), as.integer(b %/% 65536))
    low <- bitwXor(as.integer(a %% 65536), as.integer(b %% 65536))
    return(high * 65536 + low)
  }
  hash <- seed %% modulus
  for (byte in as.integer(charToRaw(string))) {
    hash <- (hash + byte) %% modulus
    hash <- (hash + hash * 1024) %% modulus
    hash <- xor32(hash, hash %/% 64)
  }
  hash <- (hash + hash * 8) %% modulus
  hash <- xor32(hash, hash %/% 2048)
  hash <- (hash + hash * 32768) %% modulus
  if (hash >= 2^31) {
    hash <- hash - modulus
  }
  return(as.integer(hash))
}

normalizeName <- function(name) {
  words <- strsplit(tolower(gsub("[^[:alnum:]]+", " ", name)), " ")[[1]]
  words <- sapply(words, SnowballC::wordStem)
  return(paste(words, collapse = " "))
}

normalizeNames <- function(names) {
  if (length(names) == 0) {
    return(as.character(c()))
  } else {
    return(sapply(names, normalizeName))
  }
}

#' Create a database reference
#'
#' @description
#' A database reference points to a database holding patient-level data in the CDM, as well as various cohort tables
#' for that database.
#'
#' The `workDatabaseSchema`, `workCohortTable`, and `workConceptSetTable` arguments are only required when running
#' cohort definition creation workflows such as `generateCohortDefinitionsUsingMonoFlowAgent()`.
#'
#' @param databaseName                  A human-readable name for the database.
#' @param connectionDetails             An R object of type `connectionDetails` created using the
#'                                      [DatabaseConnector::createConnectionDetails()] function for connecting to the
#'                                      database server.
#' @template TempEmulationSchema
#' @param cdmDatabaseSchema             The database schema containing the patient-level data in the CDM.
#' @param sensitiveCohortDatabaseSchema A database schema where the sensitive cohort can be instantiated.
#' @param sensitiveCohortTable          A table in the sensitive cohort database schema where hte sensitive cohort can
#'                                      be instantiated.
#' @param referenceCohortDatabaseSchema The name of the database schema where the reference cohorts will be stored.
#' @param referenceCohortTable          The name of the table where the reference cohorts will be stored.
#' @param candidateCohortDatabaseSchema The name of the database schema where the candidate cohorts will be
#'                                      instantiated.
#' @param candidateCohortTable          The name of the table where the candidate cohorts will be instantiated.
#' @param workDatabaseSchema            The name of the database schema where data can be written in the process of
#'                                      creating cohort definitions (e.g by agents).
#' @param workCohortTable               The name of the table where cohort data can be written in the process of
#'                                      creating cohort definitions (e.g by agents).
#' @param workConceptSetTable           The name of the table where concept set data can be written in the process of
#'                                      creating cohort definitions (e.g by agents).
#' @param databaseId                    A unique integer to denote a database. Defaults to a hash of
#'                                      `cdmDatabaseSchema`.
#'
#' @returns
#' An object of type `DatabaseReference`, to be used in various functions.
#'
#' @export
createDatabaseReference <- function(databaseName,
                                    connectionDetails,
                                    tempEmulationSchema = getOption("sqlRenderTempEmulationSchema"),
                                    cdmDatabaseSchema,
                                    sensitiveCohortDatabaseSchema,
                                    sensitiveCohortTable,
                                    referenceCohortDatabaseSchema,
                                    referenceCohortTable,
                                    candidateCohortDatabaseSchema,
                                    candidateCohortTable,
                                    workDatabaseSchema = NULL,
                                    workCohortTable = NULL,
                                    workConceptSetTable = NULL,
                                    databaseId = hashStringToInt(cdmDatabaseSchema)) {

  databaseReference <- list()
  for (name in names(formals(createDatabaseReference))) {
    databaseReference[[name]] <- get(name)
  }
  class(databaseReference) <- "DatabaseReference"
  return(databaseReference)
}

#' Get database metadata from the server
#'
#' @template DatabaseReferences
#' @template PegasusConnectionDetails
#'
#' @returns
#' A tibble with one row per database.
#'
#' @export
getDatabaseMetaData <- function(databaseReferences,
                                pegasusConnection = NULL,
                                pegasusConnectionDetails = NULL,
                                pegasusDatabaseSchema = NULL) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertList(databaseReferences, types = "DatabaseReference", min.len = 1, add = errorMessages)
  checkmate::assertClass(pegasusConnection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(pegasusConnectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(pegasusDatabaseSchema, len = 1, null.ok = TRUE, add = errorMessages)
  checkmate::reportAssertions(collection = errorMessages)

  if ((!is.null(pegasusConnection) || !is.null(pegasusConnectionDetails)) && is.null(pegasusDatabaseSchema)) {
    stop("Must provide pegasusDatabaseSchema when providing pegasusConnection or pegasusConnectionDetails.")
  }
  if (!is.null(pegasusConnectionDetails)) {
    pegasusConnection <- DatabaseConnector::connect(pegasusConnectionDetails)
    on.exit(DatabaseConnector::disconnect(pegasusConnection))
  }
  if (is.null(pegasusConnection)) {
    existingDatabaseIds <- c()
  } else {
    sql <- "
      SELECT database_id
      FROM @database_schema.database_meta_data;
    "
    existingDatabaseIds <- DatabaseConnector::renderTranslateQuerySql(
      connection = pegasusConnection,
      sql = sql,
      database_schema = pegasusDatabaseSchema,
      snakeCaseToCamelCase = TRUE
    ) |>
      pull(.data$databaseId)
  }

  metaDatas <- list()
  skipped <- 0
  for (i in seq_along(databaseReferences)) {
    databaseReference <- databaseReferences[[i]]
    if (databaseReference$databaseId %in% existingDatabaseIds) {
      skipped <- skipped + 1
      next
    }
    connection <- DatabaseConnector::connect(databaseReference$connectionDetails)
    on.exit(DatabaseConnector::disconnect(connection))

    sql <- "
      SELECT TOP 1 *
      FROM @cdm_database_schema.cdm_source;
    "
    metaData <- DatabaseConnector::renderTranslateQuerySql(
      connection = connection,
      sql = sql,
      cdm_database_schema = databaseReference$cdmDatabaseSchema,
      snakeCaseToCamelCase = TRUE
    )
    if (!"cdmReleaseIdentifier" %in% colnames(metaData)) {
      if (grepl("_v[0-9]*$", databaseReference$cdmDatabaseSchema)) {
        metaData$cdmReleaseIdentifier <- gsub("^.*_v", "", databaseReference$cdmDatabaseSchema)
      } else {
        metaData$cdmReleaseIdentifier <- ""
      }
    }
    metaData <- metaData |>
      select("cdmSourceName",
             "cdmSourceAbbreviation",
             "cdmReleaseDate",
             "cdmReleaseIdentifier",
             "vocabularyVersion") |>
      mutate(databaseId = databaseReference$databaseId,
             cdmDatabaseSchema = databaseReference$cdmDatabaseSchema,
             resultDatabaseSchema = databaseReference$referenceCohortDatabaseSchema)
    metaDatas[[i]] <- metaData
  }
  metaDatas <- bind_rows(metaDatas)
  message(sprintf("Retrieved %d meta data rows. Skipped %d because they already exist in the Pegasus database.",
                  nrow(metaDatas),
                  skipped))
  return(metaDatas)
}

circeToCaprCohortDefinition <- function(json) {
  tempFile <- tempfile(fileext = ".json")
  on.exit(unlink(tempFile))
  writeLines(json, tempFile)
  capr <- Capr::jsonToCapr(tempFile)
  capr <- strsplit(capr, "\n")[[1]]
  capr <- capr[-(1:5)]
  capr <- paste(capr, collapse = "\n")
  return(capr)
}


#' Insert cohort definitions in ATLAS
#'
#' @description
#' Inserts cohort definitions into an OHDSI Web API (ATLAS). If a cohort definition with the name already exists it is
#' assumed to be the same, and the ATLAS cohort definition ID is retrieved.
#'
#' Assumes `ROhdsiWebApi::authorizeWebApi()` has already been called if needed.
#'
#'
#' @param cohortDefinitions A tibble containing cohort definitions as generated by
#'                          `generateCohortDefinitionsUsingMonoFlowAgent()` or
#'                          `generateCohortDefinitionssUsingTemplates()`.
#' @param baseUrl The base URL of the OHDSI Web API.
#'
#' @returns
#' Returns the input cohort definition tibble with an extra `atlasCohortDefinitionId` column
#'
#' @export
insertCohortDefinitionsInAtlas <- function(cohortDefinitions, baseUrl) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertDataFrame(cohortDefinitions, min.rows = 1, add = errorMessages)
  checkmate::assertNames(colnames(cohortDefinitions), must.include = c(
    "cohortDefinitionName",
    "circeCohortExpression"
  ), add = errorMessages)
  checkmate::assertCharacter(baseUrl, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)

  cohortDefinitions$atlasCohortDefinitionId <- NA_real_
  existingCohorts <- ROhdsiWebApi::getDefinitionsMetadata(baseUrl, "cohort")
  for (i in seq_len(nrow(cohortDefinitions))) {
    cohortDefinition <- cohortDefinitions[i, ]
    metaData <- existingCohorts |>
      filter(.data$name == cohortDefinition$cohortDefinitionName)
    if (nrow(metaData) == 0) {
      message(sprintf("Uploading definition '%s'", cohortDefinition$cohortDefinitionName))
      parsedDefinition <- jsonlite::fromJSON(cohortDefinition$circeCohortExpression, simplifyVector = FALSE)
      metaData <- ROhdsiWebApi::postDefinition(
        name = cohortDefinition$cohortDefinitionName,
        category = "cohort",
        definition = parsedDefinition,
        baseUrl = baseUrl
      )
      cohortDefinitions$atlasCohortDefinitionId[i] <- pull(metaData[1, 1])
    } else {
      cohortDefinitions$atlasCohortDefinitionId[i] <- metaData$id
    }
  }
  return(cohortDefinitions)
}

#' Insert cohort definitions in ATLAS
#'
#' @description
#' Inserts cohort definitions into an OHDSI Web API (ATLAS). If a cohort definition with the name already exists it is
#' assumed to be the same, and the ATLAS cohort definition ID is retrieved.
#'
#' Assumes `ROhdsiWebApi::authorizeWebApi()` has already been called if needed.
#'
#'
#' @param cohortIds The ATLAS cohort IDs of the definitions to fetch.
#' @param phenotypeId The phenotype ID to use for these cohort definitions.
#' @param baseUrl The base URL of the OHDSI Web API.
#'
#' @returns
#' Returns a tibble with cohort definitions that can be uploaded with [uploadCohortDefinitions()].
#'
#' @export
getCohortDefinitionsFromAtlas <- function(cohortIds, phenotypeId, baseUrl) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertIntegerish(cohortIds, min.len = 1, add = errorMessages)
  checkmate::assertInt(phenotypeId, add = errorMessages)
  checkmate::assertCharacter(baseUrl, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)

  cohorts <- ROhdsiWebApi::getDefinitionsMetadata(baseUrl, "cohort")
  cohorts <- cohorts |>
    filter(.data$id %in% (cohortIds))
  missingCohortIds <- cohortIds[!cohortIds %in% cohorts$id]
  if (length(missingCohortIds) > 0) {
    stop(sprintf("Could not find cohorts with IDs: %s", paste(missingCohortIds, collapse = ", ")))
  }
  getDefinition <- function(cohortId) {
    definition <- ROhdsiWebApi::getCohortDefinition(cohortId, baseUrl = baseUrl)
    # Need RSJONIO to handle names vectors:
    json <- RJSONIO::toJSON(definition$expression, digits = 23, pretty = TRUE)
    capr <- circeToCaprCohortDefinition(json)
    return(tibble(
      cohortDefinitionName = definition$name,
      phenotypeId = phenotypeId,
      circeCohortExpression = json,
      caprCohortExpression = capr,
      cdSourceType = "User",
      valid = 1,
      atlasCohortDefinitionId = definition$id,
    ))
  }
  cohortDefinitions <- lapply(cohortIds, getDefinition)
  cohortDefinitions <- bind_rows(cohortDefinitions)
  return(cohortDefinitions)
}

quoteSqlString <- function(value) {
  paste0("'", gsub("'", "''", value, fixed = TRUE), "'")
}

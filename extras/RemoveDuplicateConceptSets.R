source("extras/Configuration.R")
library(dplyr)
pegasusConnection <- DatabaseConnector::connect(pegasusConfig$pegasusConnectionDetails)

# Find duplicate concept sets -----------------------------------------------------------
sql <- "
  SELECT concept_set.*
  FROM @database_schema.concept_set
  INNER JOIN (
    SELECT concept_set_name,
      has_descendants,
      COUNT(*) AS row_count
    FROM @database_schema.concept_set
    GROUP BY concept_set_name,
      has_descendants
    HAVING COUNT(*) > 1
  ) duplicates
  ON concept_set.concept_set_name = duplicates.concept_set_name
    AND concept_set.has_descendants = duplicates.has_descendants
  ORDER BY concept_set.concept_set_name,
    concept_set.concept_set_id;
  "
duplicateCs <-  DatabaseConnector::renderTranslateQuerySql(
  connection =  pegasusConnection,
  sql = sql,
  database_schema = pegasusConfig$pegasusDatabaseSchema,
  snakeCaseToCamelCase = TRUE
)

# Create ID mapping table -----------------------------------------------------
mapToOldest <- duplicateCs |>
  inner_join(duplicateCs |>
               group_by(conceptSetName, hasDescendants) |>
               summarise(oldestConceptSetId = min(conceptSetId), .groups = "drop"),
             by = join_by("conceptSetName", "hasDescendants")) |>
  filter(conceptSetId != oldestConceptSetId) |>
  select("conceptSetId", "oldestConceptSetId")
DatabaseConnector::insertTable(
  connection = pegasusConnection,
  tableName = "#concept_set_id_map",
  tempTable = TRUE,
  data = mapToOldest,
  camelCaseToSnakeCase = TRUE
)

# Update draft_target_to_concept_set and phenotype_to_concept_set --------------------------------------


# back up data
data <- DatabaseConnector::renderTranslateQuerySql(
  connection =  pegasusConnection,
  sql = "SELECT * FROM @database_schema.draft_target_to_concept_set;",
  database_schema = pegasusConfig$pegasusDatabaseSchema,
  snakeCaseToCamelCase = TRUE
)
saveRDS(data, "e:/temp/draft_target_to_concept_set.rds")
data <- DatabaseConnector::renderTranslateQuerySql(
  connection =  pegasusConnection,
  sql = "SELECT * FROM @database_schema.phenotype_to_concept_set;",
  database_schema = pegasusConfig$pegasusDatabaseSchema,
  snakeCaseToCamelCase = TRUE
)
saveRDS(data, "e:/temp/phenotype_to_concept_set.rds")

# replace IDs
sql <- "
  UPDATE @database_schema.@table AS table_to_update
  SET concept_set_id = m.oldest_concept_set_id
  FROM #concept_set_id_map AS m
  WHERE table_to_update.concept_set_id = m.concept_set_id;
"
DatabaseConnector::renderTranslateExecuteSql(
  connection =  pegasusConnection,
  sql = sql,
  database_schema = pegasusConfig$pegasusDatabaseSchema,
  table = "draft_target_to_concept_set"
)
DatabaseConnector::renderTranslateExecuteSql(
  connection =  pegasusConnection,
  sql = sql,
  database_schema = pegasusConfig$pegasusDatabaseSchema,
  table = "phenotype_to_concept_set"
)

# Update the concept_set_person_count table ---------------------------------------------------------------
# back up data
data <- DatabaseConnector::renderTranslateQuerySql(
  connection =  pegasusConnection,
  sql = "SELECT * FROM @database_schema.concept_set_person_count;",
  database_schema = pegasusConfig$pegasusDatabaseSchema,
  snakeCaseToCamelCase = TRUE
)
saveRDS(data, "e:/temp/concept_set_person_count.rds")
sql <- "
  WITH candidates AS (
      SELECT
          t.concept_set_id,
          m.oldest_concept_set_id,
          ROW_NUMBER() OVER (
              PARTITION BY m.oldest_concept_set_id, t.database_id
              ORDER BY t.concept_set_id
          ) AS rn
      FROM @database_schema.concept_set_person_count AS t
      JOIN #concept_set_id_map AS m ON t.concept_set_id = m.concept_set_id
      WHERE NOT EXISTS (
          SELECT 1
          FROM @database_schema.concept_set_person_count AS existing
          WHERE existing.concept_set_id = m.oldest_concept_set_id
            AND existing.database_id = t.database_id
      )
  )
  UPDATE @database_schema.concept_set_person_count AS t
  SET concept_set_id = c.oldest_concept_set_id
  FROM candidates AS c
  WHERE t.concept_set_id = c.concept_set_id
    AND c.rn = 1;
"
DatabaseConnector::renderTranslateExecuteSql(
  connection =  pegasusConnection,
  sql = sql,
  database_schema = pegasusConfig$pegasusDatabaseSchema
)
sql <- "
  DELETE FROM @database_schema.concept_set_person_count
  WHERE concept_set_id IN (SELECT concept_set_id FROM #concept_set_id_map);
"
DatabaseConnector::renderTranslateExecuteSql(
  connection =  pegasusConnection,
  sql = sql,
  database_schema = pegasusConfig$pegasusDatabaseSchema
)

# Delete entries in concept_set table ----------------------------------------------
# back up data
data <- DatabaseConnector::renderTranslateQuerySql(
  connection =  pegasusConnection,
  sql = "SELECT * FROM @database_schema.concept_set;",
  database_schema = pegasusConfig$pegasusDatabaseSchema,
  snakeCaseToCamelCase = TRUE
)
saveRDS(data, "e:/temp/concept_set.rds")


sql <- "
  DELETE FROM @database_schema.concept_set
  WHERE concept_set_id IN (SELECT concept_set_id FROM #concept_set_id_map);
"
DatabaseConnector::renderTranslateExecuteSql(
  connection =  pegasusConnection,
  sql = sql,
  database_schema = pegasusConfig$pegasusDatabaseSchema
)


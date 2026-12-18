source("extras/Configuration.R")

phenotypes <- downloadPhenotypes(pegasusConnectionDetails = pegasusConfig$pegasusConnectionDetails,
                                 pegasusDatabaseSchema = pegasusConfig$pegasusDatabaseSchema)

phenotypes |>
  as_tibble() |>
  arrange(phenotypeId) |>
  tail(n = 25) |>
  select(phenotypeId, phenotypeName, creator, timeCreated)


pegasusConnection <- DatabaseConnector::connect(pegasusConfig$pegasusConnectionDetails)

sql <- "
  SELECT *
  FROM @schema.pegasus_run_request;
"
requests <- DatabaseConnector::renderTranslateQuerySql(
  connection = pegasusConnection,
  sql = sql,
  schema = pegasusConfig$pegasusDatabaseSchema,
  snakeCaseToCamelCase = TRUE
)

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

# Format and check code:
styler::style_pkg()
OhdsiRTools::updateCopyrightYearFolder()
devtools::spell_check()

# Create manual and vignettes:
unlink("extras/Pegasus.pdf")
system("R CMD Rd2pdf ./ --output=extras/Pegasus.pdf")

pkgdown::build_site()

# Add standard concept sets to package:
library(dplyr)
connection <- DatabaseConnector::connect(
  dbms = "spark",
  connectionString = keyring::key_get("databricksConnectionString"),
  user = "token",
  password = keyring::key_get("databricksToken")
)
vocabDatabaseSchema <- "optum_extended_dod.cdm_optum_extended_dod_v4020"
toRow <- function(capr) {
  capr <- Capr::getConceptSetDetails(capr, connection, vocabDatabaseSchema)
  json <- Capr::toConceptSetJson(capr)
  return(tibble(conceptSetName = capr@Name,
                circeConceptSetExpression = json,
                caprConceptSetExpression = Pegasus:::convertCirceConceptSetToCapr(json, capr@Name),
                sourceType = "User"))
}
standardConceptSets <- bind_rows(
  toRow(Capr::cs(Capr::descendants(9201), name = "Inpatient visit")),
  toRow(Capr::cs(Capr::descendants(9202), name = "Outpatient visit")),
  toRow(Capr::cs(Capr::descendants(9203, 262), name = "Emergency room visit")),
  toRow(Capr::cs(Capr::descendants(9201, 9203, 262), name = "Inpatient or emergency room visit"))
)
readr::write_csv(standardConceptSets, "inst/StandardConceptSets.csv")
DatabaseConnector::disconnect(connection)

# Grant access to account:
pegasusConnectionDetails <- DatabaseConnector::createConnectionDetails(
  dbms = Sys.getenv("PEGASUS_DBMS"),
  server = Sys.getenv("PEGASUS_SERVER"),
  connectionString = Sys.getenv("PEGASUS_CONNECTION_STRING"),
  user = Sys.getenv("PEGASUS_DB_USER"),
  password = Sys.getenv("PEGASUS_DB_PASSWORD")
)
pegasusDatabaseSchema <- Sys.getenv("PEGASUS_DATABASE_SCHEMA")
readOnlyUser <- Sys.getenv("PEGASUS_DB_RO_USER")

connection <- DatabaseConnector::connect(pegasusConnectionDetails)
sql <- "
GRANT USAGE ON SCHEMA @schema TO \"@user\";
GRANT SELECT ON ALL TABLES IN SCHEMA @schema TO \"@user\";

ALTER DEFAULT PRIVILEGES IN SCHEMA @schema
GRANT SELECT ON TABLES TO \"@user\";
"
DatabaseConnector::renderTranslateExecuteSql(
  connection = connection,
  sql = sql,
  schema = pegasusDatabaseSchema,
  user = readOnlyUser
)
DatabaseConnector::disconnect(connection)
newConnection <- DatabaseConnector::connect(
  dbms = Sys.getenv("PEGASUS_DBMS"),
  server = Sys.getenv("PEGASUS_SERVER"),
  connectionString = Sys.getenv("PEGASUS_CONNECTION_STRING"),
  user = readOnlyUser,
  password = Sys.getenv("PEGASUS_DB_RO_PASSWORD")
)
sql <- "
SELECT COUNT(*)
FROM @schema.phenotype;
"
DatabaseConnector::renderTranslateQuerySql(
  connection = newConnection,
  sql = sql,
  schema = pegasusDatabaseSchema
)
DatabaseConnector::disconnect(newConnection)

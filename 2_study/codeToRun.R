# Copyright 2026 European Medicines Agency
#
# This software is developed by the DARWIN EU Coordination Centre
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
#
# This study code contains unmodified open-source dependencies.


renv::restore()
library(CDMConnector)

# Study parameters
cdmSchema <- Sys.getenv("CDM_SCHEMA")
writeSchema <- Sys.getenv("WRITE_SCHEMA")
cdmVersion <- "5.4" # Your OMOP CDM version: 5.3 or 5.4
minCellCount <- 5
resultsFolder <- here::here("p3-c1-019-results")

fs::dir_create(resultsFolder)

# a prefix for all temporary database tables created during this study 
writePrefix <- "tmp019_"

# on some database systems you might need to specify a catalog
# writeSchema <- c(catalog = "your database catalog", schema = writeSchema, prefix = writePrefix)

connectionDetails <- list(
  dbname = Sys.getenv("DBMS_NAME"),
  port = Sys.getenv("DBMS_PORT"),
  host = Sys.getenv("DBMS_SERVER"),
  user = Sys.getenv("DBMS_USERNAME")
)
connectionDetails[["password"]] <- Sys.getenv("DBMS_PASSWORD")

con <- do.call(
  DBI::dbConnect,
  c(list(drv = RPostgres::Postgres()), connectionDetails)
)


cdm <- cdmFromCon(
  con, 
  cdmSchema = cdmSchema,
  writeSchema = writeSchema,
  cdmVersion = "5.4",
  writePrefix = writePrefix)

 
source("RunStudy.R")

# clean up intermediate tables
tablesToDrop <- listTables(con, schema = writeSchema) %>% 
  stringr::str_subset(writePrefix)

dropTable(cdm, stringr::str_remove(tablesToDrop, writePrefix))

cdmDisconnect(cdm)



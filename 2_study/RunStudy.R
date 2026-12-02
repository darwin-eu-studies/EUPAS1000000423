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


library(dplyr)
startTime <- Sys.time()

checkmate::assertDirectoryExists(resultsFolder)
log_file <- file.path(resultsFolder, "log.txt")
logger <- log4r::logger(threshold = "INFO", appenders = list(log4r::console_appender(), log4r::file_appender(log_file)))
log4r::info(logger, "Start Study P3-C1-019 - Incidence of suicide in patients treated with finasteride and dutasteride ------------------")

.systemInfo <- function() {
  si <- utils::sessionInfo()
  lines <- c("R version:", si$R.version$version.string, "")
  lines <- c(lines, "Platform:",  si$R.version$platform, "")
  lines <- c(lines, "Locale:", si$locale, "")
  lines <- c(lines, "Attached base packages:", paste("-", si$basePkgs), "")
  lines <- c(lines, "Other attached packages:")
  for (pkg in si$otherPkgs) lines <- c(lines, paste("- ", pkg$Package, " (", pkg$Version, ")", sep = ""))
  return(paste(lines, collapse = "\n"))
}

log4r::info(logger, .systemInfo())
log4r::info(logger, "save cdm snapshot")
cdmSnapshot <- snapshot(cdm)
readr::write_csv(cdmSnapshot, file.path(resultsFolder, "cdm_snapshot.csv"))
log4r::info(logger, paste("CDM Name:", cdmSnapshot$cdm_name))

# Resolve concept sets
log4r::info(logger, "Resolve stratfication concept sets")
codelist <- CodelistGenerator::codesFromCohort(
  path = here::here("cohorts", "strata"),
  cdm = cdm,
  type = "codelist"
)

names(codelist) <- stringr::str_remove(names(codelist), "P3-C1-019.") %>% 
  stringr::str_replace_all(" ", "_") %>% 
  stringr::str_remove("_history")

# Cohort Generation -----

log4r::info(logger, "generate outcome cohorts")
suicideCohortSet <- readCohortSet(here::here("cohorts", "suicide"))
cdm <- generateCohortSet(cdm, suicideCohortSet, name = "suicide", overwrite = T)

cohortCount(cdm$suicide) %>% 
  left_join(settings(cdm$suicide)) %>% 
  readr::write_csv(file.path(resultsFolder, "suicide_cohort_counts.csv"))

log4r::info(logger, "save suicide cohort attrition")
suicideAttrition <- CohortCharacteristics::summariseCohortAttrition(cdm$suicide)
omopgenerics::exportSummarisedResult(suicideAttrition, fileName = "suicide_attrition.csv", path = resultsFolder)


log4r::info(logger, "generate general population cohort")
cdm <- IncidencePrevalence::generateDenominatorCohortSet(
  cdm,
  name = "population_denom",
  cohortDateRange = c(as.Date("2010-01-01"), as.Date("2024-08-30")),
  sex = "Male",
  daysPriorObservation = 365,
  ageGroup = list(c(18,150))
)

log4r::info(logger, "add 'no prior outcome' inclusion criteria")

compositeSuicideCodelist <- CodelistGenerator::codesFromCohort(here::here("cohorts", "suicide", "composite_suicide_events.json"), cdm, type = "codelist")

stopifnot(length(compositeSuicideCodelist) == 1)

cdm$population_denom2 <- cdm$population_denom %>% 
  PatientProfiles::addConceptIntersectFlag(
    conceptSet = compositeSuicideCodelist,
    window = list(c(-Inf, 0)),
    nameStyle = "prior_outcome",
    name = "population_denom2"
  ) %>% 
  filter(prior_outcome == 0) %>% 
  select(-prior_outcome) %>% 
  recordCohortAttrition("Has history of outcomes of interest") 

genPopAttrition <- CohortCharacteristics::summariseCohortAttrition(cdm$population_denom2)
omopgenerics::exportSummarisedResult(genPopAttrition, fileName = "general_population_attrition.csv", path = resultsFolder)

log4r::info(logger, "generate denominator cohorts")
targetDenomCohortSet <- readCohortSet(here::here("cohorts", "denom"))
cdm <- generateCohortSet(cdm, targetDenomCohortSet, name = "target_denom", overwrite = T)

log4r::info(logger, "add the general population cohort from incidence prevalence to the denominator cohort table") 
cdm <- omopgenerics::bind(cdm$population_denom2, cdm$target_denom, name = "target_denom1")

cohortCount(cdm$target_denom1) %>% 
  left_join(settings(cdm$target_denom1)) %>% 
  readr::write_csv(file.path(resultsFolder, "denominator_cohort_counts.csv"))

denomAttrition <- CohortCharacteristics::summariseCohortAttrition(cdm$target_denom)
omopgenerics::exportSummarisedResult(denomAttrition, fileName = "denom_attrition.csv", path = resultsFolder)

log4r::info(logger, "Add stratafication flags to overall denominator population")
cdm$target_denom2 <- cdm$target_denom1 %>% 
    PatientProfiles::addConceptIntersectFlag(
    conceptSet = codelist,
    window = c(-Inf, 0),
    name = "target_denom2",
    nameStyle = "any_prior_{concept_name}"
  ) %>% 
  omopgenerics::newCohortTable()

# Characterization -----
log4r::info(logger, "get suicide cohort demographics")
strata <- paste0("any_prior_", names(codelist))
ageGroup <- list(c(18,30), c(31,40), c(41,50), c(51,60), c(61,70), c(71,150))

chrSuicide <- CohortCharacteristics::summariseCharacteristics(
  cdm$suicide,
  ageGroup = ageGroup
)

log4r::info(logger, "get denominator demographics")

# get the counts for each of the suicide concept sets.
cohortIntersectFlag <- lapply(settings(cdm$suicide)$cohort_definition_id, 
                              function(.) list(targetCohortTable = "suicide", targetCohortId = ., window = list(c(0, Inf)))) %>% 
  setNames(settings(cdm$suicide)$cohort_name)

chrDenom <- CohortCharacteristics::summariseCharacteristics(
  cdm$target_denom2,
  strata = strata,
  ageGroup = ageGroup,
  conceptIntersectFlag = list(
    sexual_dysfunction = list(conceptSet = codelist["sexual_dysfunction"], window = c(-Inf, 0)),
    mental_health_disorders = list(conceptSet = codelist["mental_health_disorders"], window = c(-Inf, 0))
  ),
  cohortIntersectFlag = cohortIntersectFlag
) 

# chrDenom %>% distinct(variable_name) %>% pull

log4r::info(logger, "save characterization results")
omopgenerics::exportSummarisedResult(
  chrDenom, 
  minCellCount = minCellCount,
  fileName = "denom_characterization_results.csv",
  path = resultsFolder
)

omopgenerics::exportSummarisedResult(
  chrSuicide,
  minCellCount = minCellCount,
  fileName = "suicide_characterization_results.csv",
  path = resultsFolder
)

log4r::info(logger, "generate denominator cohorts")
cdm <- IncidencePrevalence::generateTargetDenominatorCohortSet(
  cdm, 
  name = "denom",
  targetCohortTable = "target_denom1",
  cohortDateRange = c(as.Date("2010-01-01"), as.Date("2024-08-30")),
  sex = "Male",
  timeAtRisk = list(c(0, Inf)),
  daysPriorObservation = 365)

log4r::info(logger, "Add stratafication flags to denominator population")
cdm$denom2 <- PatientProfiles::addConceptIntersectFlag(
  cdm$denom,
  conceptSet = codelist,
  window = c(-Inf, 0),
  name = "denom2",
  nameStyle = "any_prior_{concept_name}"
) %>% 
  PatientProfiles::addAge(
    ageGroup = ageGroup
  )

log4r::info(logger, "get overall and yearly suicide incidence")
incOverall <- IncidencePrevalence::estimateIncidence(
  cdm, 
  denominatorTable = "denom2",
  outcomeTable = "suicide",
  interval = c("overall", "years"),
  completeDatabaseIntervals = FALSE,
  minCellCount = minCellCount,
  strata = as.list(c(strata, "age_group"))
)

omopgenerics::exportSummarisedResult(
  incOverall,
  minCellCount = minCellCount,
  fileName = "overall_suicide_incidence_results.csv",
  path = resultsFolder
)

log4r::info(logger, "generate denominator cohorts for variable time at risk")
cdm <- IncidencePrevalence::generateTargetDenominatorCohortSet(
  cdm, 
  name = "denom_tar",
  targetCohortTable = "target_denom",
  cohortDateRange = c(as.Date("2010-01-01"), as.Date("2024-08-30")),
  sex = "Male",
  timeAtRisk = list(c(0, 365), c(365+1, 2*365), c(2*365+1, 3*365), 
                    c(3*365+1, 4*365), c(4*365+1, 5*365), c(5*365+1, 6*365), 
                    c(6*365+1, 7*365), c(7*365+1, 8*365), c(8*365+1, 9*365+1), 
                    c(9*365+1, 10*365)),
  daysPriorObservation = 365)

settings(cdm$denom_tar)

log4r::info(logger, "get overall suicide incidence by followup year")
incTar <- IncidencePrevalence::estimateIncidence(
  cdm, 
  denominatorTable = "denom_tar",
  outcomeTable = "suicide",
  interval = c("overall"),
  completeDatabaseIntervals = FALSE,
  minCellCount = minCellCount
)

omopgenerics::exportSummarisedResult(
  incTar,
  minCellCount = minCellCount,
  fileName = "suicide_incidence_results_by_followup_year.csv",
  path = resultsFolder
)

dif <- difftime(Sys.time(), startTime, units = "mins")

log4r::info(logger, "Study execution complete!")
log4r::info(logger, sprintf("The study took %.0f minutes to run", as.numeric(dif)))



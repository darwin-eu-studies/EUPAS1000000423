# Instructions

## Running the Study

1. Clone or download this repository.
2. Open `EUPAS1000000423.Rproj` in RStudio.
3. Restore the R package environment from `2_study/renv.lock` using `renv::restore(lockfile = "2_study/renv.lock")`.
4. Set the database connection environment variables required by `2_study/codeToRun.R`: `CDM_SCHEMA`, `WRITE_SCHEMA`, `DBMS_NAME`, `DBMS_PORT`, `DBMS_SERVER`, `DBMS_USERNAME`, and `DBMS_PASSWORD`.
5. From the `2_study` directory, run `codeToRun.R`.

The script creates cohort tables, executes the study analyses, writes the CSV result files to the configured local results folder, removes intermediate tables created with the study write prefix, and disconnects from the database.

## Expected Outputs

The expected study output is a set of CSV files containing cohort attrition, cohort counts, characterisation results, and incidence-rate results. Review local outputs before sharing them through an approved results-transfer process.

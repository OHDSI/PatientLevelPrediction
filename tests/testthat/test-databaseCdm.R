# Copyright 2026 Observational Health Data Sciences and Informatics
#
# This file is part of PatientLevelPrediction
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

# Multi-DBMS tests for PLP's CDM-facing SQL and extraction functions (#639):
#   - inst/sql/sql_server/CreateCohorts.sql
#   - inst/sql/sql_server/GetCohorts.sql
#   - inst/sql/sql_server/GetOutcomes.sql (cohort table & condition_era branches)
#   - inst/sql/sql_server/RemoveCohortTempTables.sql
#   - R/ExtractData.R (getPlpData)
#   - R/AdditionalCovariates.R (createCohortCovariateSettings / getCohortCovariateData)
#
# Runs in .github/workflows/database-tests.yaml with PLP_TEST_DATABASE set.
# Shared server helpers live in tests/testthat/helper-databaseServers.R.

# Converts date columns returned by DatabaseConnector across dialects (Date,
# POSIXt, character, or SQLite Unix epoch seconds) to Date while preserving
# each POSIXt object's timezone (JDBC uses local tz, DuckDB uses UTC).
toCdmDate <- function(x) {
  if (inherits(x, "Date")) {
    return(x)
  }
  if (inherits(x, "POSIXt")) {
    tz <- attr(x, "tzone")
    return(as.Date(x, tz = if (is.null(tz) || !length(tz)) "" else tz[1]))
  }
  if (is.numeric(x)) {
    return(as.Date(as.POSIXct(x, origin = "1970-01-01", tz = "UTC"), tz = "UTC"))
  }
  as.Date(x)
}

test_that("CDM SQL templates translate cleanly to all supported dialects", {
  skip_if_testing_another_database()

  createSql <- readPlpSql("CreateCohorts.sql")
  getCohortsSql <- readPlpSql("GetCohorts.sql")
  getOutcomesSql <- readPlpSql("GetOutcomes.sql")
  removeSql <- readPlpSql("RemoveCohortTempTables.sql")

  stripComments <- function(sql) {
    gsub("(?s)/\\*.*?\\*/", "", sql, perl = TRUE)
  }
  expectCleanSql <- function(sql, label) {
    cleaned <- stripComments(sql)
    expect_false(grepl("@[A-Za-z_]+", cleaned), label = paste(label, "unrendered param"))
    expect_false(grepl("\\{[^}]+\\}\\?\\{", cleaned), label = paste(label, "unrendered condition"))
  }

  for (dbms in SqlRender::listSupportedDialects()$dialect) {
    for (firstOnly in c(FALSE, TRUE)) {
      renderedCreate <- SqlRender::render(
        createSql,
        cdm_database_schema = "cdm",
        cohort_database_schema = "ohdsi",
        cohort_table = "cohort",
        cdm_version = "5",
        target_id = 1,
        study_start_date = if (firstOnly) "" else "20100101",
        study_end_date = if (firstOnly) "" else "20200101",
        first_only = firstOnly,
        washout_period = if (firstOnly) 0 else 30,
        use_sample = !firstOnly,
        sample_number = 100,
        person_hash = PatientLevelPrediction:::personHashSql("p.person_id", dbms)
      )
      translatedCreate <- SqlRender::translate(
        renderedCreate, targetDialect = dbms, tempEmulationSchema = "ohdsi"
      )
      expectCleanSql(translatedCreate, paste("CreateCohorts", firstOnly, dbms))
    }

    translatedCohorts <- SqlRender::translate(
      SqlRender::render(getCohortsSql, cdm_version = "5"),
      targetDialect = dbms, tempEmulationSchema = "ohdsi"
    )
    expectCleanSql(translatedCohorts, paste("GetCohorts", dbms))

    for (branch in list(
      list(table = "cohort", cdmVersion = "5"),
      list(table = "condition_era", cdmVersion = "5"),
      list(table = "condition_era", cdmVersion = "6")
    )) {
      translatedOutcomes <- SqlRender::translate(
        SqlRender::render(
          getOutcomesSql,
          cdm_database_schema = "cdm",
          outcome_database_schema = "ohdsi",
          outcome_table = branch$table,
          outcome_ids = c(2, 3),
          cdm_version = branch$cdmVersion
        ),
        targetDialect = dbms, tempEmulationSchema = "ohdsi"
      )
      expectCleanSql(
        translatedOutcomes,
        paste("GetOutcomes", branch$table, branch$cdmVersion, dbms)
      )
    }

    translatedRemove <- SqlRender::translate(
      removeSql, targetDialect = dbms, tempEmulationSchema = "ohdsi"
    )
    expect_gt(nchar(trimws(translatedRemove)), 0, label = paste("RemoveCohortTempTables", dbms))
  }
})

# Creates a small deterministic cohort table (<= 200 people) derived from the
# server's own observation_period and person tables:
#   cohort 1 (target): two entries per person at +400..410 and +430..445 days
#   cohort 2 (outcome 1): +435..436 days (+5 days from entry 2)
#   cohort 3 (outcome 2 & covariate cohort): +350..351 (outside [-30, 0] of
#     entry 2), +405..406, and +415..416 (both inside [-30, 0] of entry 2)
# Every person has a single observation_period >= 460 days and age >= 1 at
# +400 days. Column name obs_start_date ends in `_date` so SqlRender casts
# Spark DATEADD results back to DATE.
createCdmTestCohortTable <- function(db, maxPeople = 200L) {
  cohortTable <- uniqueDatabaseTableName("plp_cdm")
  DatabaseConnector::renderTranslateExecuteSql(
    db$connection,
    "IF OBJECT_ID('tempdb..#plp_cdm_base', 'U') IS NOT NULL
      DROP TABLE #plp_cdm_base;

    SELECT subject_id, obs_start_date
    INTO #plp_cdm_base
    FROM (
      SELECT subject_id, obs_start_date,
        ROW_NUMBER() OVER (ORDER BY subject_id) AS rn
      FROM (
        SELECT op.person_id AS subject_id,
          MIN(op.observation_period_start_date) AS obs_start_date,
          MAX(op.observation_period_end_date) AS obs_end_date,
          p.year_of_birth
        FROM @cdm_schema.observation_period op
        INNER JOIN @cdm_schema.person p ON op.person_id = p.person_id
        GROUP BY op.person_id, p.year_of_birth
        HAVING COUNT(*) = 1
      ) single_period
      WHERE DATEDIFF(DAY, obs_start_date, obs_end_date) >= 460
        AND YEAR(DATEADD(DAY, 400, obs_start_date)) - year_of_birth >= 1
    ) ranked
    WHERE rn <= @max_people;",
    cdm_schema = db$cdmSchema,
    max_people = maxPeople,
    tempEmulationSchema = db$ohdsiSchema,
    progressBar = FALSE,
    reportOverallTime = FALSE
  )
  on.exit(
    if (isTestConnectionOpen(db)) {
      executeCleanupSql(
        db$connection,
        "DROP TABLE #plp_cdm_base;",
        tempEmulationSchema = db$ohdsiSchema
      )
    },
    add = TRUE
  )

  DatabaseConnector::renderTranslateExecuteSql(
    db$connection,
    "SELECT cohort_definition_id, subject_id, cohort_start_date, cohort_end_date
    INTO @schema.@table
    FROM (
      SELECT 1 AS cohort_definition_id, subject_id,
        DATEADD(DAY, 400, obs_start_date) AS cohort_start_date,
        DATEADD(DAY, 410, obs_start_date) AS cohort_end_date
      FROM #plp_cdm_base
      UNION ALL
      SELECT 1 AS cohort_definition_id, subject_id,
        DATEADD(DAY, 430, obs_start_date) AS cohort_start_date,
        DATEADD(DAY, 445, obs_start_date) AS cohort_end_date
      FROM #plp_cdm_base
      UNION ALL
      SELECT 2 AS cohort_definition_id, subject_id,
        DATEADD(DAY, 435, obs_start_date) AS cohort_start_date,
        DATEADD(DAY, 436, obs_start_date) AS cohort_end_date
      FROM #plp_cdm_base
      UNION ALL
      SELECT 3 AS cohort_definition_id, subject_id,
        DATEADD(DAY, 350, obs_start_date) AS cohort_start_date,
        DATEADD(DAY, 351, obs_start_date) AS cohort_end_date
      FROM #plp_cdm_base
      UNION ALL
      SELECT 3 AS cohort_definition_id, subject_id,
        DATEADD(DAY, 405, obs_start_date) AS cohort_start_date,
        DATEADD(DAY, 406, obs_start_date) AS cohort_end_date
      FROM #plp_cdm_base
      UNION ALL
      SELECT 3 AS cohort_definition_id, subject_id,
        DATEADD(DAY, 415, obs_start_date) AS cohort_start_date,
        DATEADD(DAY, 416, obs_start_date) AS cohort_end_date
      FROM #plp_cdm_base
    ) entries;",
    schema = db$ohdsiSchema,
    table = cohortTable,
    tempEmulationSchema = db$ohdsiSchema,
    progressBar = FALSE,
    reportOverallTime = FALSE
  )
  cohortTable
}

# Finds one ancestor_concept_id that exists in condition_era + concept_ancestor
# for people in #cohort_person, so GetOutcomes.sql (condition_era branch) works
# regardless of which synthetic CDM a server hosts.
findConditionEraOutcomeId <- function(db) {
  res <- DatabaseConnector::renderTranslateQuerySql(
    db$connection,
    "SELECT ancestor_concept_id
    FROM (
      SELECT ancestor_concept_id,
        ROW_NUMBER() OVER (ORDER BY cnt DESC, ancestor_concept_id) AS rn
      FROM (
        SELECT ca.ancestor_concept_id,
          COUNT(*) AS cnt
        FROM #cohort_person cp
        INNER JOIN @cdm_schema.condition_era ce
          ON cp.subject_id = ce.person_id
        INNER JOIN @cdm_schema.concept_ancestor ca
          ON ce.condition_concept_id = ca.descendant_concept_id
        WHERE DATEDIFF(DAY, ce.condition_era_start_date, cp.cohort_start_date) <= cp.days_from_obs_start
          AND DATEDIFF(DAY, cp.cohort_start_date, ce.condition_era_start_date) <= cp.days_to_obs_end
        GROUP BY ca.ancestor_concept_id
      ) counts
    ) ranked
    WHERE rn = 1;",
    cdm_schema = db$cdmSchema,
    tempEmulationSchema = db$ohdsiSchema
  )
  if (nrow(res) == 0 || is.na(res[[1]][1])) {
    return(NULL)
  }
  as.integer(res[[1]][1])
}

buildCohortCovariateSettingsList <- function(ohdsiSchema, cohortTable) {
  list(
    binary = createCohortCovariateSettings(
      cohortName = "testBinary", settingId = 1,
      cohortDatabaseSchema = ohdsiSchema, cohortTable = cohortTable,
      cohortId = 3, startDay = -30, endDay = 0,
      count = FALSE, ageInteraction = FALSE, lnAgeInteraction = FALSE
    ),
    count = createCohortCovariateSettings(
      cohortName = "testCount", settingId = 2,
      cohortDatabaseSchema = ohdsiSchema, cohortTable = cohortTable,
      cohortId = 3, startDay = -30, endDay = 0,
      count = TRUE, ageInteraction = FALSE, lnAgeInteraction = FALSE
    ),
    age = createCohortCovariateSettings(
      cohortName = "testAge", settingId = 3,
      cohortDatabaseSchema = ohdsiSchema, cohortTable = cohortTable,
      cohortId = 3, startDay = -30, endDay = 0,
      count = FALSE, ageInteraction = TRUE, lnAgeInteraction = FALSE
    ),
    lnAge = createCohortCovariateSettings(
      cohortName = "testLnAge", settingId = 4,
      cohortDatabaseSchema = ohdsiSchema, cohortTable = cohortTable,
      cohortId = 3, startDay = -30, endDay = 0,
      count = FALSE, ageInteraction = FALSE, lnAgeInteraction = TRUE
    )
  )
}

for (serverDbms in names(databaseServers)) {
  test_that(paste("CDM extraction and cohort covariates work on", serverDbms), {
    dbms <- serverDbms
    skip_or_require_database(dbms)

    db <- connectTestDatabase(dbms)
    connection <- db$connection
    cdmSchema <- db$cdmSchema
    ohdsiSchema <- db$ohdsiSchema

    cohortTable <- createCdmTestCohortTable(db, maxPeople = 200L)
    deferDropTestTable(db, cohortTable)

    # Derive a study window from each person's second (+430 day) entry:
    # - When dates vary across people, use [q25, q75 + 10 days) so both
    #   studyStartDate and studyEndDate actively filter rows while keeping
    #   >= 50% of people with daysToObsEnd >= 10 (covering outcome 2 at +5).
    # - When everyone shares one obs_start_date (e.g. SynPUF), keep all rows
    #   with daysToObsEnd = 10 so outcome 2 (+5 days) still matches.
    targetDates <- DatabaseConnector::renderTranslateQuerySql(
      connection,
      "SELECT subject_id, MAX(cohort_start_date) AS entry2_date
      FROM @schema.@table
      WHERE cohort_definition_id = 1
      GROUP BY subject_id;",
      schema = ohdsiSchema,
      table = cohortTable,
      tempEmulationSchema = ohdsiSchema,
      snakeCaseToCamelCase = TRUE
    )
    nPeople <- nrow(targetDates)
    expect_gt(nPeople, 0)
    entry2Dates <- sort(toCdmDate(targetDates$entry2Date))
    q25 <- entry2Dates[max(1L, floor(nPeople / 4L))]
    q75 <- entry2Dates[ceiling(3L * nPeople / 4L)]
    startDate <- if (q25 > entry2Dates[1] && q25 < q75) q25 else entry2Dates[1]
    endDate <- q75 + 10L
    studyStartDate <- format(startDate, "%Y%m%d")
    studyEndDate <- format(endDate, "%Y%m%d")

    # --- Direct SQL & getCohortCovariateData tests (covers IRIS too) ---
    DatabaseConnector::renderTranslateExecuteSql(
      connection,
      readPlpSql("CreateCohorts.sql"),
      cdm_database_schema = cdmSchema,
      cohort_database_schema = ohdsiSchema,
      cohort_table = cohortTable,
      cdm_version = "5",
      target_id = 1,
      study_start_date = studyStartDate,
      study_end_date = studyEndDate,
      first_only = FALSE,
      washout_period = 415,
      use_sample = FALSE,
      sample_number = 0,
      person_hash = PatientLevelPrediction:::personHashSql("p.person_id", dbms),
      tempEmulationSchema = ohdsiSchema,
      progressBar = FALSE,
      reportOverallTime = FALSE
    )
    cohortPersonDropped <- FALSE
    withr::defer(if (!cohortPersonDropped && isTestConnectionOpen(db)) {
      executeCleanupSql(
        connection,
        "DROP TABLE #cohort_person;",
        tempEmulationSchema = ohdsiSchema
      )
    })

    directCohorts <- DatabaseConnector::renderTranslateQuerySql(
      connection,
      readPlpSql("GetCohorts.sql"),
      cdm_version = "5",
      tempEmulationSchema = ohdsiSchema,
      snakeCaseToCamelCase = TRUE
    )
    expectedWindowCount <- sum(entry2Dates >= startDate & entry2Dates < endDate)
    expect_equal(nrow(directCohorts), expectedWindowCount)
    if (startDate > entry2Dates[1]) {
      expect_lt(nrow(directCohorts), nPeople)
    }
    expect_true(all(c(
      "rowId", "subjectId", "targetId", "cohortStartDate",
      "daysFromObsStart", "daysToCohortEnd", "daysToObsEnd", "ageYear", "gender"
    ) %in% colnames(directCohorts)))
    expect_true(all(directCohorts$daysFromObsStart == 430))
    expect_true(all(directCohorts$ageYear >= 1))
    returnedDates <- toCdmDate(directCohorts$cohortStartDate)
    expect_true(all(returnedDates >= startDate & returnedDates < endDate))
    daysToStudyEnd <- as.integer(endDate - returnedDates)
    expect_equal(as.integer(directCohorts$daysToCohortEnd), pmin(15L, daysToStudyEnd))
    expect_true(all(as.integer(directCohorts$daysToObsEnd) <= daysToStudyEnd))
    expect_true(all(as.integer(directCohorts$daysToObsEnd) >= 1L))

    # GetOutcomes.sql: custom cohort table with multiple outcomeIds
    directOutcomes <- DatabaseConnector::renderTranslateQuerySql(
      connection,
      readPlpSql("GetOutcomes.sql"),
      cdm_database_schema = cdmSchema,
      outcome_database_schema = ohdsiSchema,
      outcome_table = cohortTable,
      outcome_ids = c(2, 3),
      cdm_version = "5",
      tempEmulationSchema = ohdsiSchema,
      snakeCaseToCamelCase = TRUE
    )
    expect_gt(nrow(directOutcomes), 0)
    expect_setequal(unique(directOutcomes$outcomeId), c(2, 3))
    expect_true(all(directOutcomes$rowId %in% directCohorts$rowId))
    expect_true(all(directOutcomes$daysToEvent[directOutcomes$outcomeId == 2] == 5))
    expect_setequal(
      unique(directOutcomes$daysToEvent[directOutcomes$outcomeId == 3]),
      c(-80, -25, -15)
    )

    # GetOutcomes.sql: condition_era + concept_ancestor branch
    conditionOutcomeId <- findConditionEraOutcomeId(db)
    if (is.null(conditionOutcomeId)) {
      if (isTRUE(db$isLocal)) {
        fail(paste("Expected non-empty condition_era on local Eunomia (", dbms, ")"))
      } else {
        message("No condition_era rows matched #cohort_person on ", dbms, "; skipping condition_era checks")
      }
    } else {
      condOutcomes <- DatabaseConnector::renderTranslateQuerySql(
        connection,
        readPlpSql("GetOutcomes.sql"),
        cdm_database_schema = cdmSchema,
        outcome_database_schema = cdmSchema,
        outcome_table = "condition_era",
        outcome_ids = conditionOutcomeId,
        cdm_version = "5",
        tempEmulationSchema = ohdsiSchema,
        snakeCaseToCamelCase = TRUE
      )
      expect_gt(nrow(condOutcomes), 0)
      expect_true(all(condOutcomes$outcomeId == conditionOutcomeId))
      expect_true(all(condOutcomes$rowId %in% directCohorts$rowId))
    }

    # R/AdditionalCovariates.R: all four cohort covariate variants against #cohort_person
    ageByRow <- stats::setNames(as.numeric(directCohorts$ageYear), as.character(directCohorts$rowId))
    covSettings <- buildCohortCovariateSettingsList(ohdsiSchema, cohortTable)
    for (variant in names(covSettings)) {
      local({
        covData <- getCohortCovariateData(
          connection = connection,
          tempEmulationSchema = ohdsiSchema,
          cdmDatabaseSchema = cdmSchema,
          cdmVersion = "5",
          cohortTable = "#cohort_person",
          rowIdField = "row_id",
          aggregated = FALSE,
          cohortIds = -1,
          covariateSettings = covSettings[[variant]]
        )
        withr::defer(Andromeda::close(covData))
        covRows <- dplyr::collect(covData$covariates)
        covRef <- dplyr::collect(covData$covariateRef)

        expect_equal(nrow(covRows), nrow(directCohorts), label = paste(dbms, variant))
        expect_equal(nrow(covRef), 1, label = paste(dbms, variant))
        expectedAge <- unname(ageByRow[as.character(covRows$rowId)])
        if (variant == "binary") {
          expect_true(all(covRows$covariateValue == 1), label = paste(dbms, variant))
        } else if (variant == "count") {
          # Entry at +350..351 is outside [-30, 0] of +430, so only 2 entries count
          expect_true(all(covRows$covariateValue == 2), label = paste(dbms, variant))
        } else if (variant == "age") {
          expect_equal(as.numeric(covRows$covariateValue), expectedAge, label = paste(dbms, variant))
        } else if (variant == "lnAge") {
          expect_equal(
            as.numeric(covRows$covariateValue),
            log(expectedAge),
            tolerance = 1e-5,
            label = paste(dbms, variant)
          )
        }
      })
    }

    # CreateCohorts.sql: first_only = TRUE keeps only the earliest (+400) entry per person
    DatabaseConnector::renderTranslateExecuteSql(
      connection,
      readPlpSql("CreateCohorts.sql"),
      cdm_database_schema = cdmSchema,
      cohort_database_schema = ohdsiSchema,
      cohort_table = cohortTable,
      cdm_version = "5",
      target_id = 1,
      study_start_date = "",
      study_end_date = "",
      first_only = TRUE,
      washout_period = 0,
      use_sample = FALSE,
      sample_number = 0,
      person_hash = PatientLevelPrediction:::personHashSql("p.person_id", dbms),
      tempEmulationSchema = ohdsiSchema,
      progressBar = FALSE,
      reportOverallTime = FALSE
    )
    firstSummary <- DatabaseConnector::renderTranslateQuerySql(
      connection,
      "SELECT COUNT(*) AS n_rows,
        MIN(days_from_obs_start) AS min_days,
        MAX(days_from_obs_start) AS max_days
      FROM #cohort_person;",
      tempEmulationSchema = ohdsiSchema,
      snakeCaseToCamelCase = TRUE
    )
    expect_equal(as.numeric(firstSummary$nRows), nPeople)
    expect_equal(as.numeric(firstSummary$minDays), 400)
    expect_equal(as.numeric(firstSummary$maxDays), 400)

    # RemoveCohortTempTables.sql (TRUNCATE TABLE needs %NOTRIGGER on IRIS)
    if (dbms == "iris") {
      DatabaseConnector::renderTranslateExecuteSql(
        connection,
        "DROP TABLE #cohort_person;",
        tempEmulationSchema = ohdsiSchema,
        progressBar = FALSE,
        reportOverallTime = FALSE
      )
    } else {
      DatabaseConnector::renderTranslateExecuteSql(
        connection,
        readPlpSql("RemoveCohortTempTables.sql"),
        tempEmulationSchema = ohdsiSchema,
        progressBar = FALSE,
        reportOverallTime = FALSE
      )
    }
    cohortPersonDropped <- TRUE
    # Close before getPlpData() so an idle connection doesn't time out on Spark
    disconnectTestDatabase(db)

    # FeatureExtraction truncates its temp tables, which needs the %NOTRIGGER
    # privilege that the IRIS test account doesn't have
    skip_if(dbms == "iris", "IRIS test account cannot run FeatureExtraction")

    # --- End-to-end getPlpData() tests ---
    baseDetails <- createDatabaseDetails(
      connectionDetails = db$connectionDetails,
      cdmDatabaseSchema = cdmSchema,
      cdmDatabaseName = dbms,
      tempEmulationSchema = ohdsiSchema,
      cohortDatabaseSchema = ohdsiSchema,
      cohortTable = cohortTable,
      outcomeDatabaseSchema = ohdsiSchema,
      outcomeTable = cohortTable,
      targetId = 1,
      outcomeIds = c(2, 3),
      cdmVersion = "5"
    )
    ageOnly <- FeatureExtraction::createCovariateSettings(useDemographicsAge = TRUE)

    # 1. washoutPeriod + studyStartDate/studyEndDate + sampleSize + multiple
    #    outcomes + all 4 cohort covariate settings combined with FeatureExtraction
    sampleTarget <- min(50L, length(unique(directCohorts$subjectId)))
    plpFull <- getPlpData(
      databaseDetails = baseDetails,
      covariateSettings = c(list(ageOnly), unname(covSettings)),
      restrictPlpDataSettings = createRestrictPlpDataSettings(
        studyStartDate = studyStartDate,
        studyEndDate = studyEndDate,
        firstExposureOnly = FALSE,
        washoutPeriod = 415,
        sampleSize = sampleTarget
      )
    )
    withr::defer(Andromeda::close(plpFull$covariateData))
    expect_equal(length(unique(plpFull$cohorts$subjectId)), sampleTarget)
    expect_true(all(plpFull$cohorts$daysFromObsStart >= 415))
    expect_setequal(unique(plpFull$outcomes$outcomeId), c(2, 3))
    covRefIds <- dplyr::collect(plpFull$covariateData$covariateRef)$covariateId
    covIdsPresent <- unique(dplyr::collect(plpFull$covariateData$covariates)$covariateId)
    analysisRef <- dplyr::collect(plpFull$covariateData$analysisRef)
    expectedCovIds <- vapply(covSettings, function(s) s$covariateId, numeric(1))
    expect_true(all(expectedCovIds %in% covRefIds))
    expect_true(all(expectedCovIds %in% covIdsPresent))
    expect_equal(anyDuplicated(analysisRef$analysisId), 0)
    expect_equal(analysisRef$isBinary[analysisRef$analysisId == 456], "Y")
    expect_equal(analysisRef$isBinary[analysisRef$analysisId == 1456], "N")

    # 2. outcomeIds = -999 (skip outcome extraction) + multi-entry sampleSize
    #    (DENSE_RANK keeps both target entries for every sampled person)
    noOutcomeDetails <- baseDetails
    noOutcomeDetails$outcomeIds <- -999
    noOutcomeSample <- min(20L, nPeople)
    plpNoOutcome <- getPlpData(
      databaseDetails = noOutcomeDetails,
      covariateSettings = ageOnly,
      restrictPlpDataSettings = createRestrictPlpDataSettings(
        firstExposureOnly = FALSE,
        sampleSize = noOutcomeSample
      )
    )
    withr::defer(Andromeda::close(plpNoOutcome$covariateData))
    expect_null(plpNoOutcome$outcomes)
    expect_equal(length(unique(plpNoOutcome$cohorts$subjectId)), noOutcomeSample)
    expect_equal(nrow(plpNoOutcome$cohorts), 2L * noOutcomeSample)

    # 3. outcomeTable = "condition_era" end-to-end via getPlpData()
    if (!is.null(conditionOutcomeId)) {
      condDetails <- createDatabaseDetails(
        connectionDetails = db$connectionDetails,
        cdmDatabaseSchema = cdmSchema,
        cdmDatabaseName = dbms,
        tempEmulationSchema = ohdsiSchema,
        cohortDatabaseSchema = ohdsiSchema,
        cohortTable = cohortTable,
        outcomeDatabaseSchema = cdmSchema,
        outcomeTable = "condition_era",
        targetId = 1,
        outcomeIds = conditionOutcomeId,
        cdmVersion = "5"
      )
      plpCond <- getPlpData(
        databaseDetails = condDetails,
        covariateSettings = ageOnly,
        restrictPlpDataSettings = createRestrictPlpDataSettings(firstExposureOnly = FALSE)
      )
      withr::defer(Andromeda::close(plpCond$covariateData))
      expect_gt(nrow(plpCond$outcomes), 0)
      expect_true(all(plpCond$outcomes$outcomeId == conditionOutcomeId))
    }
  })
}

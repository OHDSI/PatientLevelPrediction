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

# Shared harness for multi-DBMS CDM tests (.github/workflows/database-tests.yaml).
#
# The remote servers are reached through OHDSI organization secrets. Each
# database runs in its own R process (one job per database in CI) because JDBC
# drivers share a single JVM and loading some drivers after others can crash R.
# Platform enable/disable status is tracked in .github/database-platforms.json.

databaseServers <- list(
  "sqlite" = list(local = TRUE, package = "RSQLite"),
  "duckdb" = list(local = TRUE, package = "duckdb"),
  "oracle" = list(prefix = "CDM5_ORACLE", connection = "SERVER"),
  "postgresql" = list(prefix = "CDM5_POSTGRESQL", connection = "SERVER"),
  "sql server" = list(prefix = "CDM5_SQL_SERVER", connection = "SERVER"),
  "redshift" = list(prefix = "CDM5_REDSHIFT", connection = "SERVER"),
  "spark" = list(prefix = "CDM5_SPARK", connection = "CONNECTION_STRING"),
  "snowflake" = list(
    prefix = "CDM_SNOWFLAKE",
    connection = "CONNECTION_STRING",
    cdmSchema = "CDM53_SCHEMA"
  ),
  "iris" = list(prefix = "CDM_IRIS", connection = "CONNECTION_STRING"),
  "bigquery" = list(prefix = "CDM_BIG_QUERY", connection = "CONNECTION_STRING")
)

downloadedJdbcDrivers <- new.env(parent = emptyenv())

readPlpSql <- function(fileName) {
  SqlRender::readSql(system.file(
    "sql", "sql_server", fileName,
    package = "PatientLevelPrediction"
  ))
}

selectedTestDatabase <- function() {
  selected <- Sys.getenv("PLP_TEST_DATABASE")
  if (nzchar(selected) && !selected %in% names(databaseServers)) {
    stop(
      "Unknown PLP_TEST_DATABASE: '", selected, "'. Expected one of: ",
      paste(names(databaseServers), collapse = ", "),
      call. = FALSE
    )
  }
  selected
}

# In .github/workflows/database-tests.yaml, each job sets PLP_TEST_DATABASE to
# one database. Local SQLite-only unit tests skip when another DBMS is selected.
skip_if_testing_another_database <- function() {
  testthat::skip_if(
    !selectedTestDatabase() %in% c("", "sqlite"),
    "Only tested on SQLite"
  )
}

serverSetting <- function(dbms, name) {
  Sys.getenv(paste(databaseServers[[dbms]]$prefix, name, sep = "_"))
}

serverCdmSchema <- function(dbms) {
  schema <- databaseServers[[dbms]]$cdmSchema
  serverSetting(dbms, if (is.null(schema)) "CDM_SCHEMA" else schema)
}

serverIsAvailable <- function(dbms) {
  if (selectedTestDatabase() != dbms) {
    return(FALSE)
  }
  server <- databaseServers[[dbms]]
  if (isTRUE(server$local)) {
    pkg <- if (is.null(server$package)) dbms else server$package
    return(requireNamespace("Eunomia", quietly = TRUE) &&
      requireNamespace(pkg, quietly = TRUE))
  }
  credentials <- if (dbms == "bigquery") "KEY_FILE" else c("USER", "PASSWORD")
  settings <- c(server$connection, "OHDSI_SCHEMA", credentials)
  nzchar(serverCdmSchema(dbms)) &&
    all(vapply(settings, function(name) nzchar(serverSetting(dbms, name)), TRUE))
}

# Ensures a database job that selects a DBMS via PLP_TEST_DATABASE actually
# tests it: unknown names or missing secrets fail loudly instead of skipping.
skip_or_require_database <- function(dbms) {
  testthat::skip_if(
    selectedTestDatabase() != dbms,
    paste(dbms, "is not selected")
  )
  if (!serverIsAvailable(dbms)) {
    stop(dbms, " is selected in PLP_TEST_DATABASE but not configured", call. = FALSE)
  }
}

# Downloads each JDBC driver at most once per R/JVM session so running multiple
# test files in one process never overwrites a JAR loaded in the active JVM.
ensureJdbcDriverDownloaded <- function(dbms) {
  if (!isTRUE(downloadedJdbcDrivers[[dbms]])) {
    DatabaseConnector::downloadJdbcDrivers(dbms)
    downloadedJdbcDrivers[[dbms]] <- TRUE
  }
  invisible(TRUE)
}

# Masks derived secret values (e.g. URL-decoded passwords or substituted
# connection strings) in GitHub Actions logs. The leading newline guarantees
# column-0 command parsing even after testthat's SummaryReporter prints partial
# lines without a trailing newline, and flush() ensures masking takes effect
# before any subsequent stderr output.
maskGitHubSecret <- function(value) {
  if (identical(Sys.getenv("GITHUB_ACTIONS"), "true") &&
    is.character(value) && length(value) == 1L && nzchar(value)) {
    escaped <- gsub("%", "%25", value, fixed = TRUE)
    escaped <- gsub("\r", "%0D", escaped, fixed = TRUE)
    escaped <- gsub("\n", "%0A", escaped, fixed = TRUE)
    cat("\n::add-mask::", escaped, "\n", sep = "")
    flush(stdout())
  }
  invisible(NULL)
}

# DatabaseConnector::dbIsValid() on JDBC connections only checks for a non-null
# Java reference and stays TRUE after disconnect(). Track open state in a small
# mutable environment on `db` so deferred cleanups never run on closed JDBC
# connections (and without calling rJava directly, keeping R CMD check clean).
isTestConnectionOpen <- function(db) {
  !is.null(db) && isTRUE(db$state$open) &&
    isTRUE(tryCatch(DatabaseConnector::dbIsValid(db$connection), error = function(e) FALSE))
}

disconnectTestDatabase <- function(db) {
  if (!is.null(db) && isTRUE(db$state$open)) {
    db$state$open <- FALSE
    if (isTRUE(tryCatch(DatabaseConnector::dbIsValid(db$connection), error = function(e) FALSE))) {
      tryCatch(
        DatabaseConnector::disconnect(db$connection),
        error = function(e) warning("Disconnect failed: ", conditionMessage(e), call. = FALSE)
      )
    }
  }
  invisible(NULL)
}

createServerConnectionDetails <- function(dbms, env = parent.frame()) {
  if (isTRUE(databaseServers[[dbms]]$local)) {
    dbFile <- tempfile(fileext = paste0(".", dbms))
    withr::defer(unlink(dbFile, force = TRUE), envir = env)
    return(Eunomia::getEunomiaConnectionDetails(
      databaseFile = dbFile,
      dbms = dbms
    ))
  }
  ensureJdbcDriverDownloaded(dbms)
  if (dbms == "bigquery") {
    keyFile <- tempfile(fileext = ".json")
    withr::defer(unlink(keyFile, force = TRUE), envir = env)
    file.create(keyFile)
    Sys.chmod(keyFile, "0600")
    writeLines(serverSetting(dbms, "KEY_FILE"), keyFile)
    connectionString <- gsub(
      "<keyfile path>",
      normalizePath(keyFile, winslash = "/"),
      serverSetting(dbms, "CONNECTION_STRING"),
      fixed = TRUE
    )
    maskGitHubSecret(connectionString)
    return(DatabaseConnector::createConnectionDetails(
      dbms = dbms,
      user = "",
      password = "",
      connectionString = !!connectionString
    ))
  }
  user <- serverSetting(dbms, "USER")
  rawPassword <- serverSetting(dbms, "PASSWORD")
  password <- utils::URLdecode(rawPassword)
  if (!identical(password, rawPassword)) {
    maskGitHubSecret(password)
  }
  if (databaseServers[[dbms]]$connection == "SERVER") {
    server <- serverSetting(dbms, "SERVER")
    return(DatabaseConnector::createConnectionDetails(
      dbms = dbms,
      user = !!user,
      password = !!password,
      server = !!server
    ))
  }
  connectionString <- serverSetting(dbms, "CONNECTION_STRING")
  DatabaseConnector::createConnectionDetails(
    dbms = dbms,
    user = !!user,
    password = !!password,
    connectionString = !!connectionString
  )
}

# Unique table name <= 26 chars (Oracle identifier-safe) so concurrent jobs on
# shared test servers do not collide.
uniqueDatabaseTableName <- function(prefix) {
  sprintf(
    "%s_%s%s%04d",
    prefix,
    substr(.Platform$OS.type, 1, 3),
    format(Sys.time(), "%m%d%H%M%S"),
    sample.int(9999L, 1L)
  )
}

# Cleanup after a server test. It writes its own error report and only warns,
# so a failing cleanup can't replace the error report of the failure that ended
# the test, which the workflow prints.
executeCleanupSql <- function(connection, sql, ...) {
  tryCatch(
    DatabaseConnector::renderTranslateExecuteSql(
      connection,
      sql,
      ...,
      progressBar = FALSE,
      reportOverallTime = FALSE,
      errorReportFile = tempfile("cleanupErrorReport", fileext = ".txt")
    ),
    error = function(e) warning("Cleanup failed: ", conditionMessage(e), call. = FALSE)
  )
}

# Opens a connection to the selected test database and registers cleanup.
connectTestDatabase <- function(dbms, env = parent.frame()) {
  isLocal <- isTRUE(databaseServers[[dbms]]$local)
  cdmSchema <- if (isLocal) "main" else serverCdmSchema(dbms)
  ohdsiSchema <- if (isLocal) "main" else serverSetting(dbms, "OHDSI_SCHEMA")

  connectionDetails <- createServerConnectionDetails(dbms, env = env)
  connection <- DatabaseConnector::connect(connectionDetails)
  state <- new.env(parent = emptyenv())
  state$open <- TRUE
  db <- list(
    dbms = dbms,
    isLocal = isLocal,
    cdmSchema = cdmSchema,
    ohdsiSchema = ohdsiSchema,
    connectionDetails = connectionDetails,
    connection = connection,
    state = state
  )
  withr::defer(disconnectTestDatabase(db), envir = env)
  db
}

# Registers a DROP TABLE cleanup on a fresh connection once a test table exists,
# so cleanup succeeds even if the test closes the main connection early.
# Uses tryCatch(finally = ...) rather than on.exit(), because withr::defer()
# evaluates its expression in deferDropTestTable()'s already-exited frame.
# Local SQLite/DuckDB databases live in a temp file unlinked by connectTestDatabase().
deferDropTestTable <- function(db, table, env = parent.frame()) {
  if (isTRUE(db$isLocal)) {
    return(invisible(NULL))
  }
  connectionDetails <- db$connectionDetails
  schema <- db$ohdsiSchema
  withr::defer(
    tryCatch(
      {
        cleanupConnection <- DatabaseConnector::connect(connectionDetails)
        tryCatch(
          executeCleanupSql(
            cleanupConnection,
            "DROP TABLE @schema.@table;",
            schema = schema,
            table = table,
            tempEmulationSchema = schema
          ),
          finally = tryCatch(DatabaseConnector::disconnect(cleanupConnection), error = function(e) NULL)
        )
      },
      error = function(e) warning("Cleanup failed: ", conditionMessage(e), call. = FALSE)
    ),
    envir = env
  )
}

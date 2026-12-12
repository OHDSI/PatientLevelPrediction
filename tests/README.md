# Running the tests

The tests run in parallel: `Config/testthat/parallel: true` in `DESCRIPTION`
makes testthat run the test files in several R processes. Each process loads the
package and runs `setup.R`, so each builds the Eunomia fixtures once. The
slowest files are listed in `Config/testthat/start-first`, so they start first.
The processes share the Eunomia dataset in `EUNOMIA_DATA_FOLDER` and
reticulate's Python setup. If either doesn't exist yet, create it once first
(`Eunomia::getEunomiaConnectionDetails()`; `reticulate::py_require("scikit-learn")`
then `reticulate::import("sklearn")`), so the processes don't all create it at
the same time. CI does both before the tests.

testthat takes the number of processes from `getOption("Ncpus")`, then the
`TESTTHAT_CPUS` environment variable, and uses 2 otherwise. The CI workflow sets
`TESTTHAT_CPUS` to the number of cores. Locally you can set it, for example in
`~/.Renviron`:

```
TESTTHAT_CPUS=6
```

In the parallel processes, OpenMP, BLAS and DuckDB (`andromedaThreads`) use one
thread each, so the processes do not compete for the cores (`setup.R`).

On CRAN (`NOT_CRAN` not set, as in `R CMD check` without it) `tests/testthat.R`
runs the tests in one process, as before. Setting `TESTTHAT_PARALLEL` overrides
this. `devtools::test()` and the CI workflow (through `r-lib/actions/setup-r`) set
`NOT_CRAN`, so they run in parallel.

## When a parallel run fails

A test that fails or errors is listed at the end with its file, line and name,
as in one process. A test process that dies (for example in DuckDB, Java or
Python code) stops the whole run, and testthat names only the file. Run the
tests in one process to see the test, with every test up to the failure in the
output:

```r
Sys.setenv(TESTTHAT_PARALLEL = "FALSE")
devtools::test(filter = "featureEngineering")
```

When the tests fail on CI, the workflow runs them again in one process, so the
job log has that output. Coverage (`covr`) runs the tests in one process, as
code run in parallel processes would not be counted.

## Database tests

PLP's CDM-facing SQL (`CreateCohorts.sql`, `GetCohorts.sql`, `GetOutcomes.sql`,
`RemoveCohortTempTables.sql`, `R/ExtractData.R`, and `R/AdditionalCovariates.R`)
is tested across supported DBMS platforms by `.github/workflows/database-tests.yaml`,
running `tests/testthat/test-sampleSize.R` and `tests/testthat/test-databaseCdm.R`
with shared server helpers in `tests/testthat/helper-databaseServers.R`.

The workflow runs one job per database (JDBC drivers share a JVM and loading
some drivers after others can crash R):

- **Pull requests** touching CDM SQL/R or test files run the local databases
  (`sqlite`, `duckdb`), which need no secrets and work for forks.
- **Pushes** touching those files run every enabled platform in
  `.github/database-platforms.json`.
- **Manual runs** (`Actions -> Database tests -> Run workflow`) accept a
  `database` input: `enabled` (default), `all` (including disabled platforms),
  or any single platform name.

### Tracking and toggling database platforms

OHDSI test servers occasionally break for infrastructure or credential reasons
(for example, expired service keys or MFA changes). `.github/database-platforms.json`
is the single source of truth for which platforms are enabled, and the
`select-databases` job prints the full platform status table in every workflow
run's GitHub Actions summary so disabled platforms stay visible.

- **Disable a broken platform:** set `"enabled": false` and add
  `"disabledSince"` (YYYY-MM-DD) and `"reason"` (error + date/issue reference)
  in `.github/database-platforms.json`. Keep the secrets and test code in place
  so it stays ready to probe.
- **Probe a disabled platform:** run `Actions -> Database tests -> Run workflow`
  with `database` set to that platform (or `all`) — this runs it without editing
  code or re-enabling CI.
- **Re-enable a platform:** once a probe passes, set `"enabled": true` and
  remove `"disabledSince"` / `"reason"` in `.github/database-platforms.json`.

### Running locally

To run a local platform (`sqlite` or `duckdb`) without triggering `setup.R`
model fitting, copy the test files to a temporary directory (mirroring the
workflow):

```r
library(PatientLevelPrediction)
Sys.setenv(PLP_TEST_DATABASE = "duckdb", TESTTHAT_EDITION = "3")
td <- tempfile("databaseTests")
dir.create(td)
file.copy(
  c("tests/testthat/helper-databaseServers.R", "tests/testthat/test-databaseCdm.R"),
  td
)
testthat::test_dir(td)
```

(Running `testthat::test_file("tests/testthat/test-databaseCdm.R")` directly
still sources `tests/testthat/setup.R`, which fits fixtures when
`NOT_CRAN="true"`.)

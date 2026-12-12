# Save the plpData to folder

`savePlpData` saves an object of type plpData to folder.

## Usage

``` r
savePlpData(plpData, file, envir = NULL, overwrite = FALSE)
```

## Arguments

- plpData:

  An object of type `plpData` as generated using `getPlpData`.

- file:

  The name of the folder where the data will be written. The folder
  should not yet exist.

- envir:

  The environment for to evaluate variables when saving

- overwrite:

  Whether to force overwrite an existing file

## Value

Called for its side effect, the data will be written to a set of files
in the folder specified by the user.

## Examples

``` r
data("simulationProfile")
plpData <- simulatePlpData(simulationProfile, n = 20, seed = 42)
#> Generating covariates
#> Generating cohorts
#> duckdb keeps downloaded extensions and secrets in a temporary directory:
#> ℹ /tmp/RtmpFg5pqW/duckdb
#> This is removed when the R session ends.
#> • Extensions are re-downloaded each session.
#> • Secrets are lost.
#> ℹ Run duckdb(shared_home = TRUE) (or create ~/.duckdb) to keep them (suitable for most users).
#> ℹ Run duckdb(shared_home = FALSE) to accept the temporary directory (and silence this message).
#> ℹ See ?duckdb_storage for details and alternatives.
#> Generating outcomes
saveLoc <- file.path(tempdir(), "savePlpData")
savePlpData(plpData, saveLoc)
#> duckdb keeps downloaded extensions and secrets in a temporary directory:
#> ℹ /tmp/RtmpFg5pqW/duckdb
#> This is removed when the R session ends.
#> • Extensions are re-downloaded each session.
#> • Secrets are lost.
#> ℹ Run duckdb(shared_home = TRUE) (or create ~/.duckdb) to keep them (suitable for most users).
#> ℹ Run duckdb(shared_home = FALSE) to accept the temporary directory (and silence this message).
#> ℹ See ?duckdb_storage for details and alternatives.
#> duckdb keeps downloaded extensions and secrets in a temporary directory:
#> ℹ /tmp/RtmpFg5pqW/duckdb
#> This is removed when the R session ends.
#> • Extensions are re-downloaded each session.
#> • Secrets are lost.
#> ℹ Run duckdb(shared_home = TRUE) (or create ~/.duckdb) to keep them (suitable for most users).
#> ℹ Run duckdb(shared_home = FALSE) to accept the temporary directory (and silence this message).
#> ℹ See ?duckdb_storage for details and alternatives.
dir(saveLoc, full.names = TRUE)
#> [1] "/tmp/RtmpFg5pqW/savePlpData/cohorts.rds"        
#> [2] "/tmp/RtmpFg5pqW/savePlpData/covariates"         
#> [3] "/tmp/RtmpFg5pqW/savePlpData/metaData.rds"       
#> [4] "/tmp/RtmpFg5pqW/savePlpData/outcomes.rds"       
#> [5] "/tmp/RtmpFg5pqW/savePlpData/simulationTruth.rds"
#> [6] "/tmp/RtmpFg5pqW/savePlpData/timeRef.rds"        

# clean up
unlink(saveLoc, recursive = TRUE)
```

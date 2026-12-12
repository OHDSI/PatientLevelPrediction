# Generate simulated data

`simulateplpData` creates a plpData object with simulated data.

## Usage

``` r
simulatePlpData(plpDataSimulationProfile, n = 10000, seed = NULL)
```

## Arguments

- plpDataSimulationProfile:

  An object of type `plpDataSimulationProfile` as generated using the  
  `createplpDataSimulationProfile` function.

- n:

  The size of the population to be generated.

- seed:

  An optional seed for the random number generator. If provided

## Value

An object of type `plpData`.

## Details

This function generates simulated data that is in many ways similar to
the original data on which the simulation profile is based.

## Examples

``` r
# first load the simulation profile to use
data("simulationProfile")
# then generate the simulated data
plpData <- simulatePlpData(simulationProfile, n = 100, seed = 42)
#> Generating covariates
#> Generating cohorts
#> duckdb keeps downloaded extensions and secrets in a temporary directory:
#> ℹ /tmp/RtmpEZoLmB/duckdb
#> This is removed when the R session ends.
#> • Extensions are re-downloaded each session.
#> • Secrets are lost.
#> ℹ Run duckdb(shared_home = TRUE) (or create ~/.duckdb) to keep them (suitable for most users).
#> ℹ Run duckdb(shared_home = FALSE) to accept the temporary directory (and silence this message).
#> ℹ See ?duckdb_storage for details and alternatives.
#> Generating outcomes
nrow(plpData$cohorts)
#> [1] 100
```

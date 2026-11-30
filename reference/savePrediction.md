# Saves the prediction dataframe to a json file

Saves the prediction dataframe to a json file

## Usage

``` r
savePrediction(prediction, dirPath, fileName = "prediction.json")
```

## Arguments

- prediction:

  The prediciton data.frame

- dirPath:

  The directory to save the prediction json

- fileName:

  The name of the json file that will be saved

## Value

                           The file location where the prediction was saved

## Details

Saves the prediction data frame returned by predict.R to an json file
and returns the fileLocation where the prediction is saved

## Examples

``` r
prediction <- data.frame(
  rowIds = c(1, 2, 3),
  outcomeCount = c(0, 1, 0),
  value = c(0.1, 0.9, 0.2)
)
saveLoc <- file.path(tempdir())
savePrediction(prediction, saveLoc)
#> [1] "/tmp/Rtmp7KwxJC/prediction.json"
dir(saveLoc)
#>  [1] "bslib-75c6fa7174b435157de4484d8e348aad"
#>  [2] "downlit"                               
#>  [3] "duckdb"                                
#>  [4] "file1ef8102dae42.duckdb"               
#>  [5] "file1ef8102dae42.duckdb.wal"           
#>  [6] "file1ef819b2e5f3.duckdb"               
#>  [7] "file1ef819b2e5f3.duckdb.wal"           
#>  [8] "file1ef81e94627e.duckdb"               
#>  [9] "file1ef81e94627e.duckdb.wal"           
#> [10] "file1ef82f0475cc.duckdb"               
#> [11] "file1ef830b876f1"                      
#> [12] "file1ef83a324ccb.duckdb"               
#> [13] "file1ef83bd008bc.duckdb"               
#> [14] "file1ef84244d95e"                      
#> [15] "file1ef843f7fab4"                      
#> [16] "file1ef845461e92.duckdb"               
#> [17] "file1ef845461e92.duckdb.wal"           
#> [18] "file1ef85365c1ea.duckdb"               
#> [19] "file1ef85365c1ea.duckdb.wal"           
#> [20] "file1ef853f31384"                      
#> [21] "file1ef85fec6a18.duckdb"               
#> [22] "file1ef85fec6a18.duckdb.wal"           
#> [23] "file1ef867fdcf1d.duckdb"               
#> [24] "file1ef867fdcf1d.duckdb.wal"           
#> [25] "file1ef86ebd4820.duckdb"               
#> [26] "file1ef86ebd4820.duckdb.wal"           
#> [27] "file1ef878d78d4d.duckdb"               
#> [28] "prediction.json"                       
#> [29] "temp_libpath1ef85ee369c9"              

# clean up
unlink(file.path(saveLoc, "prediction.json"))
```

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
#> [1] "/tmp/RtmpYBBaOL/prediction.json"
dir(saveLoc)
#>  [1] "bslib-75c6fa7174b435157de4484d8e348aad"
#>  [2] "downlit"                               
#>  [3] "duckdb"                                
#>  [4] "file229311135732"                      
#>  [5] "file229313e7e1d.duckdb"                
#>  [6] "file229313e7e1d.duckdb.wal"            
#>  [7] "file229314580a03.duckdb"               
#>  [8] "file229314580a03.duckdb.wal"           
#>  [9] "file229334c33906.duckdb"               
#> [10] "file229334c33906.duckdb.wal"           
#> [11] "file2293416640bc.duckdb"               
#> [12] "file22934313a591"                      
#> [13] "file229351ed3a56"                      
#> [14] "file229356ab46a6.duckdb"               
#> [15] "file229356ab46a6.duckdb.wal"           
#> [16] "file22935b433fd4.duckdb"               
#> [17] "file22935b433fd4.duckdb.wal"           
#> [18] "file229371fa9fab.duckdb"               
#> [19] "file229371fa9fab.duckdb.wal"           
#> [20] "file2293a6a80f6"                       
#> [21] "prediction.json"                       
#> [22] "temp_libpath22933a1c85c4"              

# clean up
unlink(file.path(saveLoc, "prediction.json"))
```
